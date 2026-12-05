// The notes an edition prints in the margins beside its text's columns
// (Borgnet's Albert the Great: "Solutio.", "Ad 2.", "Sed contra.", "Ad
// object. 1.", "Quæstiuncula 1."), dropped from its pages as surya read
// them: the blocks beside the columns, and a note OCR ran into a paragraph
// beside it, at its beginning ("<b>Solutio.</b> SOLUTIO. Dicendum ...") or
// at the end of a line ("ULTERIUS quæritur de libidine. Quæst. 2."). A
// quaestiuncula's note, the only place its number is printed, is kept, as a
// heading before the paragraph it's beside ("Quæstiuncula 1."), numbered as
// read, or counted where it wasn't (see numberQuaestiunculae); with the
// notes surya missed, read with tesseract (../ocr_margin_notes.py, see
// withNotesRead). Pure functions.
import type { SuryaBlock, SuryaPage } from '../types.ts';
import { strip_tags, squash } from './book_pages.ts';
import { romanValue } from './quaracchi_sentences.ts';

// The narrowest a block of the columns' text is, and the widest a note is
// (of the page's width)
const COLUMN_WIDTH = 0.25;
const NOTE_WIDTH   = 0.15;

// How far a note may reach into a column (a ragged edge), and a block of the
// text must reach past it into the margin to have run a note into it (pixels)
const EDGE   = 15;
const MARGIN = 30;

// How far a quaestiuncula's note may be above or below the top of the
// paragraph it's beside
const BESIDE = 45;

// A quaestiuncula's note, as OCR reads it: "Quæstiuncula 2.", "Quæstun-cula
// 1.", "Quæst. 3.", "Quest. 1.", "Ducest. 2." (but not a reply to one, "Ad
// quæst. 2.")
const QUAESTIUNCULA = /^(?:[QD]u[æaeœo]*st|Qu\w*cula)/i;
const NUMBER        = /(\d+|\b[IVX]+)\s*[.,]?\s*$/;

// A block's text, squashed, its hyphens at line ends joined ("Quæstun-cula")
const textOf = (block: { html: string }): string => (
  squash(strip_tags(block.html)).replace(/(\p{L})- (\p{L})/gu, '$1$2').replace(/(\p{L})-(\p{Ll})/gu, '$1$2')
);

const isOutside = (block: SuryaBlock): boolean => (
  ['PageHeader', 'PageFooter', 'Footnote'].includes(block.label)
);

// The value at a quantile of numbers (sorted)
const quantile = (values: number[], q: number): number => {
  const sorted = [...values].sort((a, b) => a - b);
  return sorted[Math.min(sorted.length - 1, Math.floor(q * sorted.length))]!;
};

// The tallest a block of a line is (pixels): taller ones are paragraphs,
// justified, whose sides are the columns' (but where a note runs into them)
const LINE = 45;

// The left edge of a page's text and its right edge: the outer sides of its
// paragraphs (of each column's, of two), the innermost (one a note runs into
// goes past it, and on some pages most do), or none without two paragraphs
export const columnEdges = (page: SuryaPage): { left: number, right: number } | undefined => {
  const width      = page.image_bbox[2];
  const paragraphs = page.blocks.filter((b) => (
    (b.label === 'Text' || b.label === 'SectionHeader')
    && b.bbox[2] - b.bbox[0] > width * COLUMN_WIDTH && b.bbox[3] - b.bbox[1] > LINE
  ));
  // of two columns: paragraphs beginning far apart (more than a column's
  // width less a margin), the left column's those nearer the leftmost
  const starts = paragraphs.map((b) => b.bbox[0]);
  const first  = Math.min(...starts);
  const last   = Math.max(...starts);
  const two    = last - first > width * COLUMN_WIDTH;
  const lefts  = paragraphs.filter((b) => b.bbox[0] < (first + last) / 2);
  const rights = paragraphs.filter((b) => b.bbox[0] >= (first + last) / 2);

  const left  = paragraphs.length < 2 ? 0 : Math.max(...(two ? lefts : paragraphs).map((b) => b.bbox[0]));
  const right = paragraphs.length < 2 ? 0 : Math.min(...(two ? rights : paragraphs).map((b) => b.bbox[2]));

  // none where the paragraphs don't make out a text's width
  if (paragraphs.length < 2 || right - left < width * COLUMN_WIDTH) {
    return undefined;
  }
  else {
    return { left, right };
  }
};

// Whether a block is a note in a margin, beside the columns
const isMarginNote = (block: SuryaBlock, edges: { left: number, right: number }, width: number): boolean => (
  !isOutside(block)
  && block.bbox[2] - block.bbox[0] < width * NOTE_WIDTH
  && (block.bbox[2] <= edges.left + EDGE || block.bbox[0] >= edges.right - EDGE)
);

// The note OCR ran into the beginning of a block of the text, set in bold or
// italics (the text's first words are in capitals, "SOLUTIO.", "AD ALIUD",
// or a verse's number, "<b>4</b>", which aren't notes): the note's words, up
// to the text's first word in capitals; the note and the block's html left
const LEADING = /^(\s*(?:<p>)?\s*)<(b|i)>(.*?)<\/\2>/s;

export const leadingNote = (html: string): { note: string, html: string } | undefined => {
  const m = html.match(LEADING);
  if (m === null) {
    return undefined;
  }

  const [whole, open, tag, inner] = m as unknown as [string, string, string, string];
  // the note's part: up to a word in capitals of two letters or more
  const capital                   = inner.search(/(?<![\p{L}])\p{Lu}{2,}(?![\p{Ll}])/u);
  const note                      = squash(strip_tags(capital < 0 ? inner : inner.slice(0, capital)));
  const kept                      = capital < 0 ? '' : inner.slice(capital).trim();

  if (!/\p{Ll}/u.test(note)) {
    return undefined;
  }
  else {
    const rest = html.slice(whole.length).replace(/^\s+/, '');
    return {
      note,
      html: kept.length > 0 ? `${ open }<${ tag }>${ kept }</${ tag }> ${ rest }` : `${ open }${ rest }`,
    };
  }
};

// Notes OCR ran into the end of a line of a paragraph beside them (in mixed
// case: the text prints "SED CONTRA", "SOLUTIO", "AD PRIMUM" in capitals),
// and a quaestiuncula's ("Quæst. 2.", "Quest. II", "Quæstiunc.", but not
// "Quæstio", "Quæstionum")
const INLINE_NOTE   = /\s*(?<![\p{L}])(?:Sed\s+contr\w*[.,]?|Solutio\.|Ad\s+(?:object\.?\s*|quæst\.?\s*)?\d+\.?|Ad\s+object\.|Objectio\.|Text\.\s*et\s*com\.?)(?=[\s«»,<]|$)/gu;
const INLINE_QUAEST = /\s*(?<![\p{L}])(?:Qu[æa]e?st(?:iunc(?:ula)?)?|Quest|Quæstun-?cula)(?![\p{L}])\.?\s*(?:(?:\d+|[IVX]+\b)\s*\.?|¶)?(?=[\s«»<]|$|\p{Lu})/u;

// A paragraph's html without the notes run into its lines, and the
// quaestiuncula's note among them
export const inlineNotes = (html: string): { html: string, quaestiuncula?: string } => {
  const found   = html.match(INLINE_QUAEST);
  const without = (found === null ? html : html.replace(INLINE_QUAEST, ' ')).replace(INLINE_NOTE, '');

  // without the tags left empty ("<b></b>")
  const cleaned = without.replace(/<(b|i)>\s*<\/\1>/g, '').replace(/ {2,}/g, ' ').replace(/ +(<\/)/g, '$1');
  return found === null ? { html: cleaned } : { html: cleaned, quaestiuncula: found[0].trim() };
};

// The notes run into a paragraph's beginning that are known by their words
// (where the paragraph doesn't run into the margin: its box as the others')
const KNOWN_NOTE = /^(?:Solutio|Sed\s+contr|Ad\s+(?:\d|object|qu)|Objectio|Qu[æa]e?st|Quest|Dubitatio)/i;

const knownLeadingNote = (html: string): ReturnType<typeof leadingNote> => {
  const merged = leadingNote(html);
  return merged !== undefined && KNOWN_NOTE.test(merged.note) ? merged : undefined;
};

// A quaestiuncula's heading, its number as the note reads it (none when it
// reads none)
export const quaestiunculaHeading = (note: string): string | undefined => {
  const text = textOf({ html: note });
  if (!QUAESTIUNCULA.test(text) || /^Ad\b/i.test(text)) {
    return undefined;
  }
  else {
    const number = text.match(NUMBER);
    const value  = number === null ? null : /\d/.test(number[1]!) ? Number(number[1]) : romanValue(number[1]!);
    return value === null ? 'Quæstiuncula.' : `Quæstiuncula ${ value }.`;
  }
};

const headingBlock = (beside: SuryaBlock, at: SuryaBlock['bbox'], text: string): SuryaBlock => ({
  ...beside,
  label:         'SectionHeader',
  raw_label:     'Section-Header',
  html:          `<h4>${ text }</h4>`,
  bbox:          at,
  polygon:       [[at[0], at[1]], [at[2], at[1]], [at[2], at[3]], [at[0], at[3]]],
  reading_order: beside.reading_order - 0.5,
});

// The block of the text a note in a margin is beside: in the column on its
// side of the page, the one whose top is nearest the note's, or, of none
// near, the one it's in
const besideOf = (note: SuryaBlock, text: SuryaBlock[], width: number): SuryaBlock | undefined => {
  const left   = note.bbox[0] < width / 2;
  const column = text.filter((b) => ((b.bbox[0] + b.bbox[2]) / 2 < width / 2) === left);
  const top    = note.bbox[1];
  const near   = column
    .filter((b) => Math.abs(b.bbox[1] - top) <= BESIDE)
    .sort((a, b) => Math.abs(a.bbox[1] - top) - Math.abs(b.bbox[1] - top))[0];

  return near ?? column.find((b) => b.bbox[1] <= top && b.bbox[3] >= top);
};

// A page without the notes in its margins, its quaestiunculae's kept as
// headings; as it is, without columns
export const withoutMarginNotes = (page: SuryaPage): SuryaPage => {
  const edges = columnEdges(page);
  const width = page.image_bbox[2];

  if (edges === undefined) {
    return page;
  }

  const notes    = page.blocks.filter((b) => isMarginNote(b, edges, width));
  const headings: SuryaBlock[] = [];
  const text     = page.blocks.filter((b) => !notes.includes(b)).map((b) => {
    const runsOut = b.bbox[0] < edges.left - MARGIN || b.bbox[2] > edges.right + MARGIN;

    if (isOutside(b)) {
      return b;
    }
    else {
      const merged = runsOut ? leadingNote(b.html) : knownLeadingNote(b.html);
      const inline = runsOut ? inlineNotes(merged?.html ?? b.html) : { html: merged?.html ?? b.html };
      const notes  = [merged?.note, inline.quaestiuncula].filter((n) => n !== undefined);
      const at     = [b.bbox[0], b.bbox[1], b.bbox[0] + 1, b.bbox[1] + 1] as SuryaBlock['bbox'];
      notes.map(quaestiunculaHeading).filter((h) => h !== undefined).slice(0, 1)
        .forEach((heading) => headings.push(headingBlock(b, at, heading)));
      return { ...b, html: inline.html };
    }
  });

  const body = text.filter((b) => !isOutside(b));
  for (const note of notes) {
    const heading = quaestiunculaHeading(note.html);
    const beside  = heading === undefined ? undefined : besideOf(note, body, width);
    if (heading !== undefined && beside !== undefined) {
      headings.push(headingBlock(beside, [beside.bbox[0], note.bbox[1], beside.bbox[0] + 1, note.bbox[3]], heading));
    }
  }

  return { ...page, blocks: [...text, ...onePerParagraph(headings)].sort((a, b) => a.reading_order - b.reading_order) };
};

// One heading before a paragraph (a note surya read, and tesseract again, or
// run into it too): the first with a number
const onePerParagraph = (headings: SuryaBlock[]): SuryaBlock[] => {
  const kept = new Map<number, SuryaBlock>();
  for (const h of headings) {
    const before = kept.get(h.reading_order);
    if (before === undefined || !/\d/.test(before.html) && /\d/.test(h.html)) {
      kept.set(h.reading_order, h);
    }
  }
  return [...kept.values()];
};

// The notes surya missed, read with tesseract (../ocr_margin_notes.py's
// margin_notes.json: blocks, in the results' pixels), on the page they're on
export type NoteRead = { page: number, bbox: SuryaBlock['bbox'], html: string };

export const withNotesRead = (page: SuryaPage, notes: NoteRead[]): SuryaPage => {
  const own = notes.filter((n) => n.page === page.page);
  const at  = Math.max(0, ...page.blocks.map((b) => b.reading_order)) + 1;

  return own.length === 0 ? page : {
    ...page,
    blocks: [...page.blocks, ...own.map((n, i): SuryaBlock => ({
      polygon:       [[n.bbox[0], n.bbox[1]], [n.bbox[2], n.bbox[1]], [n.bbox[2], n.bbox[3]], [n.bbox[0], n.bbox[3]]],
      confidence:    0,
      label:         'Text',
      raw_label:     'Text',
      reading_order: at + i,
      html:          n.html,
      skipped:       false,
      error:         false,
      bbox:          n.bbox,
    }))],
  };
};

// A quaestiuncula's heading (as withoutMarginNotes makes it), and the
// heading of an article (or distinction, question, member, particula),
// which they're numbered within
const QUAESTIUNCULA_HEADING = /^<h4>Quæstiuncula(?: (\d+))?\.<\/h4>$/;
const ARTICLE               = /^(?:ARTICULUS|DISTINCTIO|MEMBRUM|PARTICULA|QU(?:Æ|AE)STIO)\b/;

// A work's pages (in order), the quaestiunculae's headings numbered: as read,
// when it's the next one or a little past it (one between unread), else
// counted, from 1 after an article's heading
export const numberQuaestiunculae = (pages: SuryaPage[]): SuryaPage[] => {
  let count = 0;

  return pages.map((page) => ({
    ...page,
    blocks: page.blocks.map((b) => {
      const quaestiuncula = b.label === 'SectionHeader' ? b.html.match(QUAESTIUNCULA_HEADING) : null;

      if (quaestiuncula !== null) {
        const read = quaestiuncula[1] === undefined ? null : Number(quaestiuncula[1]);
        count      = read !== null && read > count && read <= count + 2 ? read : count + 1;
        return { ...b, html: `<h4>Quæstiuncula ${ count }.</h4>` };
      }
      else {
        if (!isOutside(b) && ARTICLE.test(textOf(b).toUpperCase())) {
          count = 0;
        }
        return b;
      }
    }),
  }));
};

// A page without the summaries an edition prints in its margins beside the
// text (the Vivès Scotus: "Refutatur sententia Thomæ.", "In Oxon. num. 4."),
// the narrow blocks beside its columns, nothing else taken from it: none of
// the notes above, known by their words, which in another edition are text
// ("dist. 24, quæst. 2"); as it is, without columns
export const withoutMarginBlocks = (page: SuryaPage): SuryaPage => {
  const edges = columnEdges(page);
  const width = page.image_bbox[2];

  return edges === undefined
    ? page
    : { ...page, blocks: page.blocks.filter((b) => !isMarginNote(b, edges, width)) };
};
