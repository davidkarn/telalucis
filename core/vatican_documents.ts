// The Latin documents of the popes from Pius IX to Pius XI on vatican.va
// (their encyclicals, letters, constitutions, motu proprio, briefs, bulls,
// allocutions), those published by 1930, in the public domain in the US: each
// a book of its own, by its pope, its year the date in its address. A
// document's page gives its text, then, after a rule (<hr>), its notes:
// "*A.A.S., vol. XII (1879), pp. 97-115." for where it was printed, and
// "(1) Ephes., V, 32." for those its text marks "(1)". Its paragraphs are
// cut into pages of about PAGE_WORDS words, numbered but with no printed
// numbers (it has none), each note on the page with its mark. Pure
// functions; cli/commands/import_vatican_documents.command.ts fetches the
// pages and carries out the actions saving the books.
import type { AppActionStep } from '../actions/app_actions.ts';
import type { Page, PageBlock, SuryaPage } from '../types.ts';
import type { PlacedCitation } from './footnote_extraction.ts';
import { BLOCK_TAGS, inlineHtml, textOf } from './aquinas_html.ts';
import { scriptureCitations } from './latin_scripture.ts';

export const VATICAN = 'https://www.vatican.va';

// The last year of documents in the public domain in the US
export const LAST_YEAR = 1930;

// The popes, as their documents' addresses name them, and as the collection's
// authors are named
export const POPES: Record<string, string> = {
  'pius-ix':     'Pius IX, Pope, 1792-1878',
  'leo-xiii':    'Leo XIII, Pope, 1810-1903',
  'pius-x':      'Pius X, Pope, Saint, 1835-1914',
  'benedict-xv': 'Benedict XV, Pope, 1854-1922',
  'pius-xi':     'Pius XI, Pope, 1857-1939',
};

// The kinds of documents, by the folders they're in, as they're named in
// Latin
const KINDS: Record<string, string> = {
  'encyclicals':         'Litterae encyclicae',
  'letters':             'Epistula',
  'apost_constitutions': 'Constitutio apostolica',
  'apost-constitutions': 'Constitutio apostolica',
  'motu_proprio':        'Motu proprio',
  'briefs':              'Breve',
  'bulls':               'Bulla',
  'speeches':            'Allocutio',
  'homilies':            'Homilia',
  'apost_exhortations':  'Adhortatio apostolica',
};

// The folders listing a pope's documents in Latin: .../la/<folder>.index.html
export const INDEX_FOLDERS = Object.keys(KINDS);

// About how many words of its text a page is given
export const PAGE_WORDS = 1500;

const MONTHS = ['ianuarii', 'februarii', 'martii', 'aprilis', 'maii', 'iunii', 'iulii', 'augusti',
                'septembris', 'octobris', 'novembris', 'decembris'];

// A document, by its address
export type VaticanDocument = {
  path: string,   // /content/leo-xiii/la/encyclicals/documents/hf_l-xiii_enc_...html
  pope: string,   // leo-xiii
  kind: string,   // its folder: encyclicals ('documents' for Pius IX's)
  year: number,
  incipit: string, // its first words, as its address gives them: aeterni patris
  kindName: string | null, // its kind in Latin, null when not known
};

// The documents' addresses linked from an index page, in Latin
export const documentPaths = (html: string): string[] => [...new Set(
  [...html.matchAll(/\/content\/[a-z-]+\/la\/(?:[a-z_-]+\/)?documents\/[^"'#?\s]+\.html/g)].map((m) => m[0]),
)].sort();

// A year from the 8 digits in an address: DDMMYYYY mostly, YYYYMMDD in some
const yearOf = (digits: string): number | null => {
  const last  = Number(digits.slice(4));
  const first = Number(digits.slice(0, 4));

  if (last >= 1800 && last <= 2030) {
    return last;
  }
  else if (first >= 1800 && first <= 2030) {
    return first;
  }
  else {
    return null;
  }
};

const capitalized = (s: string) => s.charAt(0).toUpperCase() + s.slice(1);

// A document by its address: hf_l-xiii_enc_04081879_aeterni-patris.html, or
// for Pius IX's allocutio-multiplices-inter-25-septembris-1865.html; null
// for one whose year isn't in it
export const vaticanDocument = (path: string): VaticanDocument | null => {
  const m    = path.match(/^\/content\/([a-z-]+)\/la\/(?:([a-z_-]+)\/)?documents\/([^/]+)\.html$/);
  const name = m?.[3] ?? '';
  const hf   = name.match(/^hf_[^_]+_[^_]+_(\d{8})_(.+)$/);
  const pix  = name.match(/^([a-z]+)-(.+?)-(\d{1,2})-([a-z]+)-(\d{4})$/);

  if (m === null || POPES[m[1]!] === undefined) {
    return null;
  }
  else if (hf !== null && yearOf(hf[1]!) !== null) {
    return {
      path, pope: m[1]!, kind: m[2] ?? 'documents', year: yearOf(hf[1]!)!,
      incipit: hf[2]!.replace(/-/g, ' '), kindName: KINDS[m[2] ?? ''] ?? null,
    };
  }
  else if (pix !== null && MONTHS.some((month) => pix[4]!.startsWith(month.slice(0, 3)))) {
    return {
      path, pope: m[1]!, kind: m[2] ?? 'documents', year: Number(pix[5]),
      incipit: pix[2]!.replace(/-/g, ' '), kindName: capitalized(pix[1]!),
    };
  }
  else {
    return null;
  }
};

// The same documents listed in two folders (a bull among the bulls and the
// constitutions) kept once, the first by its address
export const uniqueDocuments = (docs: VaticanDocument[]): VaticanDocument[] => {
  const seen = new Set<string>();

  return [...docs].sort((a, b) => a.path.localeCompare(b.path)).filter((d) => {
    const name = d.path.split('/').at(-1)!;
    const kept = !seen.has(name);
    seen.add(name);
    return kept;
  });
};

const folded = (s: string) => s.normalize('NFD').replace(/[̀-ͯ]/g, '').toLowerCase();

// Its first words as its page's title writes them ("Aeterni Patris"), else
// as its address does, the first capitalized
export const incipitOf = (doc: VaticanDocument, pageTitle: string): string => {
  const words = doc.incipit.split(' ');
  const shown = pageTitle.split(/\s+/);
  const start = shown.findIndex((_, k) => (
    words.every((w, j) => folded(shown[k + j] ?? '').replace(/[^a-z0-9]/g, '') === w.replace(/[^a-z0-9]/g, ''))
  ));

  return start >= 0
    ? shown.slice(start, start + words.length).join(' ').replace(/[,.;:]+$/, '')
    : capitalized(doc.incipit);
};

// Its book's title: its first words, and its kind ("Aeterni Patris. Litterae
// encyclicae")
export const documentTitle = (doc: VaticanDocument, pageTitle: string): string => {
  const incipit = incipitOf(doc, pageTitle);
  return doc.kindName === null ? incipit : `${ incipit }. ${ doc.kindName }`;
};

const slug = (s: string) => folded(s).replace(/[^a-z0-9]+/g, '-').replace(/^-|-$/g, '');

// Its book's id: its pope, year and first words (leo-xiii-1879-aeterni-patris)
export const documentBookId = (doc: VaticanDocument): string => (
  `${ doc.pope }-${ doc.year }-${ slug(doc.incipit) }`.slice(0, 120)
);

// The page's title (<title>)
export const pageTitle = (html: string): string => (
  textOf(html.match(/<title>([\s\S]*?)<\/title>/i)?.[1] ?? '')
);

// The page's document: what's between its start (<div class="testo">) and
// end (<!-- /TESTO -->), without the links to its translations; '' when the
// page has none
const documentHtml = (html: string): string => {
  const start = html.indexOf('<div class="testo">');
  const end   = html.indexOf('<!-- /TESTO -->', start);

  return start < 0 || end < 0
    ? ''
    : html.slice(start, end)
      .replace(/<!--[\s\S]*?-->/g, '')
      .replace(/<div class="translation-field">[\s\S]*?<\/div>/i, '')
      .replace(/<p class="copyright"[\s\S]*?<\/p>/gi, '');
};

// A paragraph, as it's cut from the page: its inline HTML, and whether it's
// centred (a heading)
type Paragraph = { html: string, centred: boolean };

const paragraphsOf = (html: string): Paragraph[] => {
  const parts: Paragraph[] = [];
  let centred              = false;

  // the tags it's cut at are its odd pieces, the text between them its even
  const pieces = html.split(/(<\/?(?:p|h[1-6]|div|center|blockquote|li|td|tr|table)\b[^>]*>)/i);

  for (const [k, piece] of pieces.entries()) {
    if (k % 2 === 1) {
      centred = /^<(?:p|h[1-6]|div|center)\b/i.test(piece)
        && /align\s*=\s*"?center|text-align:\s*center|^<center|^<h[1-6]/i.test(piece);
    }
    else {
      for (const line of piece.split(/<br\s*\/?>\s*(?=(?:<[^>]+>\s*)*(?:\(\d+\)|\[\d+\]|\*))/i)) {
        const inline = inlineHtml(line.replace(BLOCK_TAGS, ' '));
        if (textOf(inline).length > 0) {
          parts.push({ html: inline, centred });
        }
      }
    }
  }

  return parts;
};

// A note: its mark ("1", "*") and text, as inline HTML
type Note = { mark: string, html: string };

// The notes' paragraphs, a note each, or continuing the one before
const notesOf = (paragraphs: Paragraph[]): Note[] => paragraphs.reduce<Note[]>((notes, p) => {
  const m = p.html.match(/^\s*(?:<[^>]+>\s*)*(?:\((\d+)\)|\[(\d+)\]|(\d+)\.\s|(\*+))/);

  if (m !== null) {
    return [...notes, { mark: m[1] ?? m[2] ?? m[3] ?? m[4]!, html: p.html }];
  }
  else if (notes.length > 0) {
    const last = notes.at(-1)!;
    return [...notes.slice(0, -1), { ...last, html: `${ last.html } ${ p.html }` }];
  }
  else {
    return notes;
  }
}, []);

// A note's block: its mark shown as a footnote's (<sup>1</sup> ...)
const noteHtml = (note: Note): string => (
  `<sup>${ note.mark }</sup> ${ note.html.replace(/^\s*((?:<[^>]+>\s*)*)(?:\(\d+\)|\[\d+\]|\d+\.\s|\*+)\s*/, '$1') }`
);

// The text's marks of its notes ("(1)", "[1]") shown as footnotes' marks
// (<sup>1</sup>), those of notes it has only
const markedHtml = (html: string, marks: Set<string>): string => html
  .replace(/\s?(?:\((\d+)\)|\[(\d+)\])/g, (whole, a?: string, b?: string) => (
    marks.has(a ?? b ?? '') ? `<sup>${ a ?? b }</sup>` : whole
  ))
  .replace(/<sup>\s*\(?(\d+)\)?\s*<\/sup>/g, '<sup>$1</sup>');

// The notes marked in a paragraph's HTML
const marksIn = (html: string): string[] => (
  [...html.matchAll(/<sup>(\d+|\*+)<\/sup>|(\*+)(?=<\/|\s|$)/g)].map((m) => m[1] ?? m[2]!)
);

const block = (label: PageBlock['label'], html: string): PageBlock => (
  { bbox: [0, 0, 0, 0], label, html, citations: [] }
);

const wordCount = (html: string) => textOf(html).split(/\s+/).filter((w) => w.length > 0).length;

// The document's pages: its paragraphs in pages of about PAGE_WORDS words
// (headings as SectionHeader blocks, the rest Text), each followed by the
// notes marked in it (those whose marks aren't found, on the last), and the
// Scripture its text cites in parentheses ("(Matth. XXVIII, 19)") as its
// citations; none when the page has no text
export const documentPages = (bookId: string, html: string): Page[] => {
  const doc       = documentHtml(html);
  const rule      = doc.search(/<hr\b/i);
  const text      = paragraphsOf(rule < 0 ? doc : doc.slice(0, rule));
  const notes     = rule < 0 ? [] : notesOf(paragraphsOf(doc.slice(rule)));
  const marks     = new Set(notes.map((n) => n.mark));
  const marked    = text.map((p) => ({ ...p, html: markedHtml(p.html, marks) }));
  const runs      = marked.reduce<Paragraph[][]>((pages, p) => {
    const last  = pages.at(-1) ?? [];
    const words = last.reduce((n, q) => n + wordCount(q.html), 0);
    return pages.length === 0 || (words >= PAGE_WORDS && !p.centred)
      ? [...pages, [p]]
      : [...pages.slice(0, -1), [...last, p]];
  }, []);
  const onPage    = runs.map((run) => new Set(run.flatMap((p) => marksIn(p.html))));
  const placed    = new Set(onPage.flatMap((s) => [...s]));

  return runs.map((run, k) => {
    const pageNumber = k + 1;
    const own        = notes.filter((n) => onPage[k]!.has(n.mark) && onPage.findIndex((s) => s.has(n.mark)) === k);
    const unplaced   = k === runs.length - 1 ? notes.filter((n) => !placed.has(n.mark)) : [];

    return {
      pageNumber,
      printedPageNumber: '',
      blocks:            [
        ...run.map((p) => (p.centred && wordCount(p.html) <= 40
          ? block('SectionHeader', p.html)
          : { ...block('Text', p.html), citations: scriptureCitations(bookId, pageNumber, p.html) })),
        ...[...own, ...unplaced].map((n) => block('Footnote', noteHtml(n))),
      ],
    };
  });
};

// A document's book, as it's saved
export type DocumentBook = { id: string, title: string, author: string, url: string, year: number };

// The document's book (in Latin), its pages and the Scripture they cite,
// and its year, as actions
export const importDocumentActions = (book: DocumentBook, pages: Page[]): AppActionStep[] => [
  {
    id:   'saveBook',
    cmd:  'modelAction',
    data: {
      model:  'Books',
      act:    'saveBook',
      params: [{ id: book.id, title: book.title, author: book.author, url: book.url, language: 'la' }, pages],
    },
  },
  (results) => (
    results['saveBook']?.success === true
      ? {
          cmd:  'modelAction',
          data: { model: 'PublicationYears', act: 'saveYears', params: [[{ id: book.id, year: book.year }]] },
        }
      : { cmd: 'log', data: [`  ${ book.id }: not saved:`, results['saveBook']?.errorMessage] }
  ),
];

const LATIN_WORDS  = new Set(('et in est ad quod cum non ac atque ut nos nobis nostri nostra quae qui '
  + 'sed etiam enim vel per ex eius eorum sunt esse apostolicam benedictionem dilecti fratres').split(' '));
const MODERN_WORDS = new Set(('il della che di per la le e una sono del dei nel con alla the and of '
  + 'les des du est-ce que der die und das la el los').split(' '));

// Whether a document listed in Latin is: its body's words more often Latin's
// commonest than a modern language's (the collection's detector, wanting
// longer texts, misses its short letters)
export const isLatinDocument = (pages: Page[]): boolean => {
  const words  = pages.flatMap((p) => p.blocks)
    .filter((b) => b.label !== 'Footnote')
    .flatMap((b) => textOf(b.html).toLowerCase().split(/[^a-z]+/));
  const latin  = words.filter((w) => LATIN_WORDS.has(w)).length;
  const modern = words.filter((w) => MODERN_WORDS.has(w)).length;

  return latin > 0 && latin > modern;
};

// A document's pages with footnotes as the footnotes' extraction reads them
// (see lib/footnote_batch_extraction.ts): as surya's would be, blocks in
// order
export const footnoteScans = (pages: Page[]): SuryaPage[] => pages
  .filter((p) => p.blocks.some((b) => b.label === 'Footnote'))
  .map((p) => ({
    page:       p.pageNumber,
    image_bbox: [0, 0, 0, 0],
    blocks:     p.blocks.map((b, k) => ({
      polygon: [], confidence: 1, label: b.label, raw_label: 'Text', reading_order: k, html: b.html,
      skipped: false, error: false, bbox: b.bbox,
    })),
  }));

// The citations a document's pages were given as they were read (the
// Scripture its text cites), as placed in their blocks
export const pageCitationsPlaced = (pages: Page[]): PlacedCitation[] => pages.flatMap((p) => (
  p.blocks.flatMap((b, position) => b.citations.map((citation) => ({ pageNumber: p.pageNumber, position, citation })))
));
