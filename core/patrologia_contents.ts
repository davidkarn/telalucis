// The contents of a volume of the Patrologia Latina, as an LLM reads them
// from its two tables and its running heads: the Elenchus at its front, its
// authors and their works with the columns they begin at, and the Ordo
// rerum at its end, the same with each work's books, chapters, letters and
// sermons. Its works are asked for first (see ENTRIES_PROMPT), then their
// parts (DIVISIONS_PROMPT): asked for at once, the parts were left out. Here
// are the text sent, the prompts, and the checks on what they give. Pure
// functions; cli/commands/import_patrologia.command.ts makes the requests.
import type { JSONSchema7, JSONSchema7Definition } from 'json-schema';
import type { ORResponseFormat } from '../lib/open_router.ts';
import type { SuryaPage } from '../types.ts';

const text = (html: string) => html
  .replace(/<\/(?:p|h\d|li|tr|br)>|<br\s*\/?>/gi, '\n')
  .replace(/<\/t[dh]>/gi, ' \t ')
  .replace(/<[^>]+>/g, ' ')
  .replace(/[ \t]+/g, ' ')
  .replace(/ *\n */g, '\n')
  .trim();

const ELENCHUS = /ELENCHUS|IN HOC TOMO|ORDO RERUM/i;
// (in capitals, as the table heads itself: "ordo rerum" is a phrase too)
const ORDO     = /ORDO\s+RERUM|INDEX\s+OPERUM|QU[AÆE]+\s+IN\s+HOC\s+TOMO\s+CONTINENTUR/;

// How many scans the Elenchus may run to, and how far into the volume it is
const ELENCHUS_SCANS = 3;
const FRONT          = 16;

// The scans of the volume's two tables (by their places among its scans):
// the Elenchus (from the first of the front scans heading it so, to the
// first with columns: see core/patrologia_columns.ts), and the Ordo rerum
// (from the scan it begins on, in the volume's last third, to the end)
export const contentsScans = (
  scans: SuryaPage[], columns: (number | undefined)[],
): { elenchus: number[], ordo: number[] } => {
  const heading  = (s: SuryaPage) => s.blocks.slice(0, 6).map((b) => text(b.html)).join(' ');
  const front    = scans.slice(0, FRONT).findIndex((s) => ELENCHUS.test(heading(s)));
  const elenchus = front === -1 ? [] : scans.slice(front, front + ELENCHUS_SCANS)
    .map((_, k) => front + k)
    .filter((i, k) => k === 0 || columns.slice(front, i + 1).every((c) => c === undefined));
  const from     = Math.floor(scans.length * 2 / 3);
  const end      = scans.findIndex((s, i) => i >= from && s.blocks.some((b) => ORDO.test(text(b.html))));
  const ordo     = end === -1 ? [] : scans.slice(end).map((_, k) => end + k);

  return { elenchus, ordo };
};

// How many pages back a running head counts as seen, and the most heads given
const HEADS_SEEN = 6;
const MAX_HEADS  = 400;

// The volume's running heads, without their columns, each with the first
// column it heads, when it wasn't heading the pages just before ("col. 101:
// IN D. PAULI EPIST. COMMENTARII."): where its works and their parts begin,
// for a volume without tables (or tables misread)
export const headsOutline = (scans: SuryaPage[], columns: (number | undefined)[]): string => {
  const heads = scans.map((s) => s.blocks
    .filter((b) => b.label === 'PageHeader')
    .map((b) => text(b.html).replace(/^\d{1,4}\b|\b\d{1,4}$/g, '').trim())
    .filter((t) => t.length > 3));
  const lines = heads.flatMap((hs, i) => {
    const seen = new Set(heads.slice(Math.max(0, i - HEADS_SEEN), i).flat());
    return columns[i] === undefined ? [] : hs.filter((h) => !seen.has(h)).map((h) => `col. ${ columns[i] }: ${ h }`);
  });

  return lines.slice(0, MAX_HEADS).join('\n');
};

// The tables' text, a scan after another, for the model: the Ordo rerum's
// first scan from its heading (the index before it ends on that scan)
export const contentsText = (scans: SuryaPage[], tables: { elenchus: number[], ordo: number[] }): string => {
  const scanText = (i: number) => {
    const texts = scans[i]!.blocks.filter((b) => b.label !== 'PageFooter').map((b) => text(b.html));
    const from  = i === tables.ordo[0] ? Math.max(0, texts.findIndex((t) => ORDO.test(t))) : 0;
    return texts.slice(from).filter((t) => t.length > 0).join('\n');
  };
  const table    = (name: string, at: number[]) => (
    at.length === 0 ? `${ name }: (not found)` : `${ name }:\n\n${ at.map(scanText).join('\n\n') }`
  );

  return `${ table('ELENCHUS', tables.elenchus) }\n\n${ table('ORDO RERUM', tables.ordo) }`;
};

// What's sent for a volume: its tables, then its running heads
export const volumeText = (scans: SuryaPage[], columns: (number | undefined)[]): string => (
  `${ contentsText(scans, contentsScans(scans, columns)) }\n\nRUNNING HEADS:\n${ headsOutline(scans, columns) }`
);

// A work, or another piece the tables list (front matter: prolegomena, an
// editor's notice, a life; an index), as the model gives it
export type ContentsEntry = {
  kind: 'work' | 'front matter' | 'index',
  // its author's heading as the volume prints it ("S. BERNARDUS ABBAS
  // CLARÆ-VALLENSIS"), and their name as a library catalogues it
  // ("Bernard, of Clairvaux, Saint, 1090 or 1091-1153")
  heading: string,
  author: string,
  title: string,
  // its first column; null for one numbered in roman numerals (prolegomena)
  column: number | null,
  // whether it continues a work begun in the volume before
  continued: boolean,
};

const object = (properties: Record<string, JSONSchema7Definition>): JSONSchema7 => ({
  type: 'object', additionalProperties: false, required: Object.keys(properties), properties,
});

export const ENTRIES_FORMAT: ORResponseFormat = {
  type:        'json_schema',
  json_schema: {
    name:   'volume_contents',
    strict: true,
    schema: object({
      entries: {
        type:  'array',
        items: object({
          kind:      { type: 'string', enum: ['work', 'front matter', 'index'] },
          heading:   { type: 'string' },
          author:    { type: 'string' },
          title:     { type: 'string' },
          column:    { type: ['integer', 'null'] },
          continued: { type: 'boolean' },
        }),
      },
    }),
  },
};

const VOLUME = `You are given one volume of Migne's Patrologia Latina as OCR read it (with misread
letters and digits): its two tables of contents, the ELENCHUS at its front, listing the volume's
authors (each a heading in capitals) and their works with the columns they begin at ("col. 101", or
"ibid." for the same column as the work before), and the ORDO RERUM at its end, listing the same in
more detail, with the parts of each work and their columns; either may be missing. Then its RUNNING
HEADS: each running head printed atop its pages, with the first column it heads, where it begins.
The volume is numbered by columns, two to a page, and its columns only increase: where the OCR
misread a column ("4011" for 1011), choose the reading that fits between its neighbours. Use the
running heads to check where works and parts begin, and to find them when the tables are missing.`;

export const ENTRIES_PROMPT = `${ VOLUME }

Return every entry, in the order of the volume, each with:
- kind: "work" for a work of an author (a treatise, a commentary, a collection of letters or
  sermons, a chronicle, a poem, charters, a council's acts); "front matter" for what an editor
  wrote about an author or work (prolegomena, a historical notice, testimonies, an editor's preface,
  notes and observations printed apart from the text) and for a life of the author; "index" for
  the volume's indexes (index rerum, index of authors, the Ordo rerum itself).
- heading: the author's heading the entry is printed under, as printed but with OCR errors put right.
- author: that author's name as a library catalogues it: surname-less medieval names as
  "Forename, of Place, Title, dates" ("Peter, the Venerable, approximately 1092-1156", "Bernard,
  of Clairvaux, Saint, 1090 or 1091-1153", "Hugh, of Saint-Victor, 1096?-1141", "Lanfranc,
  Archbishop of Canterbury, approximately 1005-1089"), in English; with a surname, "Surname,
  Forename, dates". Give the dates when you know them. For a work by someone other than the
  heading's author (a life by a disciple, a letter to the author), its own author's; for front
  matter by an editor, the editor's when named, else the heading's author's; "Anonymous" for an
  anonymous work.
- title: its Latin title in normal capitalization ("Commentaria in Epistolas S. Pauli"), the OCR
  put right, without the column or "col.".
- column: the column it begins at; the column of the entry before for "ibid."; null when its
  columns are numbered in roman numerals (prolegomena before the first work).
- continued: true only when the entry is the continuation of a work begun in the volume before
  ("continuatio", "sequitur", or the same work's later books with no new title).

Leave out nothing the tables list as a separate work, however short, but not a work's parts (its
books, chapters, letters, prefaces): a collection of letters is one entry. Do not invent columns:
give only those printed (read rightly).`;

// A division of a work, as the model gives it: its number in each of its
// levels ("Liber II, caput 3": book 2, chapter 3), its first column, and its
// name ("Epist. XLV. -- Ad Godulfum")
export type ContentsDivision = {
  parts: { type: DivisionKind, value: number }[],
  column: number,
  name: string,
};

export const DIVISION_KINDS = [
  'part', 'book', 'chapter', 'letter', 'sermon', 'homily', 'question', 'distinction', 'article',
] as const;
export type DivisionKind = typeof DIVISION_KINDS[number];

export const DIVISIONS_FORMAT: ORResponseFormat = {
  type:        'json_schema',
  json_schema: {
    name:   'work_divisions',
    strict: true,
    schema: object({
      works: {
        type:  'array',
        items: object({
          work:      { type: 'integer' },
          divisions: {
            type:  'array',
            items: object({
              parts: {
                type:  'array',
                items: object({
                  type:  { type: 'string', enum: [...DIVISION_KINDS] },
                  value: { type: 'integer' },
                }),
              },
              column: { type: 'integer' },
              name:   { type: 'string' },
            }),
          },
        }),
      },
    }),
  },
};

export const DIVISIONS_PROMPT = `${ VOLUME }

After the volume come its WORKS, numbered, each with its first column. Return, for each work whose
numbered parts the Ordo rerum (or, without it, the running heads) lists, those parts, in order:
its books, chapters, letters, sermons, homilies, questions, distinctions or articles, each with
- parts: their kind and number, outer before inner ("Liber II, cap. 3" is [book 2, chapter 3]; a
  letter numbered XLV is [letter 45]; a chapter of a book is given with its book);
- column: the column it begins at, at or after its work's and before the next work's;
- name: its heading as listed, shortened to at most 80 characters ("Epist. XLV. -- Ad Godulfum").
Give every numbered part listed, however many, with work: the work's number. Leave out unnumbered
parts (prefaces, prologues) and works without numbered parts.`;

// The works numbered for DIVISIONS_PROMPT, after the volume
export const worksList = (entries: ContentsEntry[]): string => `WORKS:\n${ entries
  .map((e, i) => `${ i + 1 }. col. ${ e.column ?? '-' }: ${ e.title } (${ e.author })`)
  .join('\n') }`;

// The entries' columns put in order: one that doesn't fit between the
// entries' around it (a misread kept by the model) given the one's before
// it; and what's wrong, for the log
export const checkedEntries = (
  entries: ContentsEntry[], volumeColumns: (number | undefined)[],
): { entries: ContentsEntry[], problems: string[] } => {
  const problems: string[] = [];
  const known    = new Set(volumeColumns.flatMap((c) => (c === undefined ? [] : [c, c + 1])));
  const last     = Math.max(0, ...known);
  const checked  = entries.map((e, i) => {
    const before = entries.slice(0, i).map((b) => b.column).findLast((c) => c !== null) ?? 0;
    const after  = entries.slice(i + 1).map((b) => b.column).find((c) => c !== null) ?? last + 1;
    if (e.column !== null && (e.column < before || e.column > after || e.column > last + 1)) {
      problems.push(`"${ e.title }": column ${ e.column } out of order (${ before }-${ after })`);
      return { ...e, column: before };
    }
    else if (e.column !== null && !known.has(e.column)) {
      problems.push(`"${ e.title }": column ${ e.column } not on any page read`);
      return e;
    }
    else {
      return e;
    }
  });

  return { entries: checked, problems };
};

// Each entry's divisions as the model gives them (see DIVISIONS_PROMPT),
// those outside its columns left out; and how many, for the log
export const checkedDivisions = (
  entries: ContentsEntry[], answer: { work: number, divisions: ContentsDivision[] }[],
): { divisions: ContentsDivision[][], problems: string[] } => {
  const problems: string[] = [];
  const divisions = entries.map((e, i) => {
    const given = answer.filter((a) => a.work === i + 1).flatMap((a) => a.divisions);
    const end   = entries.slice(i + 1).map((b) => b.column).find((c) => c !== null && c > (e.column ?? 0));
    const kept  = given.filter((d) => (
      e.column !== null && d.column >= e.column && (end === undefined || end === null || d.column < end)
    ));
    if (kept.length < given.length) {
      problems.push(`"${ e.title }": ${ given.length - kept.length } of ${ given.length } parts outside its columns`);
    }
    return kept;
  });

  return { divisions, problems };
};
