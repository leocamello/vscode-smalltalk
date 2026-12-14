// Formatting providers (US-416): document / range / on-type. Thin LSP adapters
// over the pure whitespace-only formatter core (server/src/format/formatter.ts,
// ADR-0005). Each returns TextEdit[]. Pure: text in, edits out. Formatting is
// always available as of 1.0 (US-902) — it graduated out of the opt-in
// `smalltalk.format.enable` gate; the editor's own format gestures / formatOnSave
// are the trigger, and the rewriter stays whitespace-only + idempotent.

import { Position, Range, TextEdit, type FormattingOptions } from 'vscode-languageserver-types';
import { formatSource, lineIndentDepth, type FormatOptions } from '../format/formatter';
import { tokenize } from '../parser/lexer';
import { TokenKind } from '../parser/token';

/** Resolved `smalltalk.format.*` settings (see package.json contributes). */
export interface FormatSettings {
  indentSize: number;
  cascades: 'align' | 'preserve';
  keywordWrap: number;
  blockStyle: 'preserve' | 'expand';
}

export const DEFAULT_FORMAT_SETTINGS: FormatSettings = {
  indentSize: 4,
  cascades: 'align',
  keywordWrap: 100,
  blockStyle: 'preserve',
};

/** On-type trigger characters we act on (must mirror the advertised capability). */
const ON_TYPE_TRIGGERS = new Set([']', '\n', ';']);

/** Merge the editor's FormattingOptions (tabs/spaces) with the smalltalk knobs. */
function toFormatOptions(lsp: FormattingOptions, s: FormatSettings): FormatOptions {
  return {
    indentSize: s.indentSize,
    insertSpaces: lsp.insertSpaces,
    cascades: s.cascades,
    keywordWrap: s.keywordWrap,
    blockStyle: s.blockStyle,
  };
}

const eolOf = (text: string): string => (text.includes('\r\n') ? '\r\n' : '\n');

const indentUnit = (lsp: FormattingOptions, s: FormatSettings): string =>
  lsp.insertSpaces ? ' '.repeat(Math.max(1, s.indentSize)) : '\t';

/** End position of the whole document, EOL-agnostic. */
function endPosition(text: string): Position {
  let line = 0;
  let lastBreak = 0;
  for (let i = 0; i < text.length; i++) {
    if (text.charCodeAt(i) === 10) {
      line += 1;
      lastBreak = i + 1;
    }
  }
  return Position.create(line, text.length - lastBreak);
}

/** Whole-document formatting: one replace edit, or none if already normalized / disabled. */
export function formatDocument(text: string, lsp: FormattingOptions, settings: FormatSettings): TextEdit[] {
  const formatted = formatSource(text, toFormatOptions(lsp, settings));
  if (formatted === text) return [];
  return [TextEdit.replace(Range.create(Position.create(0, 0), endPosition(text)), formatted)];
}

/** Range formatting: format the whole document for full parse/indent context, then
 *  project only the formatted lines corresponding to the requested range (#117). */
export function formatRange(
  text: string,
  range: Range,
  lsp: FormattingOptions,
  settings: FormatSettings,
): TextEdit[] {
  const eol = eolOf(text);
  const origLines = text.split(eol);
  const startLine = Math.max(0, range.start.line);
  // A selection ending at column 0 of a later line does not include that line.
  let endLine = range.end.line;
  if (range.end.character === 0 && endLine > startLine) endLine -= 1;
  endLine = Math.min(endLine, origLines.length - 1);
  if (endLine < startLine) return [];

  const fullFormatted = formatSource(text, toFormatOptions(lsp, settings));
  if (fullFormatted === text) return [];

  // Map the selected lines through the invariant non-EOF token stream so
  // in-class methods, blocks, and multi-line expansions keep full context.
  const origTokens = tokenize(text).tokens.filter((t) => t.kind !== TokenKind.EOF);
  const fmtTokens = tokenize(fullFormatted).tokens.filter((t) => t.kind !== TokenKind.EOF);
  if (origTokens.length !== fmtTokens.length) return [];

  let firstIdx = -1;
  let lastIdx = -1;
  for (let i = 0; i < origTokens.length; i++) {
    const tok = origTokens[i];
    if (!tok || tok.endPos.line < startLine || tok.startPos.line > endLine) continue;
    if (firstIdx === -1) firstIdx = i;
    lastIdx = i;
  }
  if (firstIdx === -1) return [];

  // Widen the token span until its lines hold no other token, in the original
  // or the formatted text: the edit swaps whole lines, so a line shared with a
  // token outside the span would drop or duplicate that token. Blank lines
  // selected before the first token or after the last are left alone, as
  // whole-document formatting keeps them.
  const line = (toks: typeof origTokens, i: number, end: boolean): number => {
    const t = toks[i];
    return t ? (end ? t.endPos.line : t.startPos.line) : -1;
  };
  for (let changed = true; changed; ) {
    changed = false;
    while (
      firstIdx > 0 &&
      (line(origTokens, firstIdx - 1, true) >= line(origTokens, firstIdx, false) ||
        line(fmtTokens, firstIdx - 1, true) >= line(fmtTokens, firstIdx, false))
    ) {
      firstIdx--;
      changed = true;
    }
    while (
      lastIdx < origTokens.length - 1 &&
      (line(origTokens, lastIdx + 1, false) <= line(origTokens, lastIdx, true) ||
        line(fmtTokens, lastIdx + 1, false) <= line(fmtTokens, lastIdx, true))
    ) {
      lastIdx++;
      changed = true;
    }
  }

  const replaceStartLine = line(origTokens, firstIdx, false);
  const replaceEndLine = line(origTokens, lastIdx, true);
  const fmtLines = fullFormatted.split(eolOf(fullFormatted));
  const fmtStartLine = line(fmtTokens, firstIdx, false);
  const fmtEndLine = line(fmtTokens, lastIdx, true);

  const origSlice = origLines.slice(replaceStartLine, replaceEndLine + 1).join(eol);
  const fmtSlice = fmtLines.slice(fmtStartLine, fmtEndLine + 1).join(eol);
  if (fmtSlice === origSlice) return [];

  return [
    TextEdit.replace(
      Range.create(
        Position.create(replaceStartLine, 0),
        Position.create(replaceEndLine, (origLines[replaceEndLine] ?? '').length),
      ),
      fmtSlice,
    ),
  ];
}

/** On-type formatting: re-indent the current line to its block depth (dedent on `]`, indent after `[`). */
export function formatOnType(
  text: string,
  position: Position,
  ch: string,
  lsp: FormattingOptions,
  settings: FormatSettings,
): TextEdit[] {
  if (!ON_TYPE_TRIGGERS.has(ch)) return [];
  const eol = eolOf(text);
  const lines = text.split(eol);
  if (position.line >= lines.length) return [];

  const lineText = lines[position.line] ?? '';
  const leading = /^[\t ]*/.exec(lineText)?.[0] ?? '';
  const want = indentUnit(lsp, settings).repeat(lineIndentDepth(text, position.line));
  if (leading === want) return [];
  return [TextEdit.replace(Range.create(Position.create(position.line, 0), Position.create(position.line, leading.length)), want)];
}
