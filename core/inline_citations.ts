// Citations inline in an author's own text, not in footnotes ("Ità Less.
// lib. 2 c. 11 d. 21.", "D. Thomas in 1 p., q. 25, art. 2"): each found by
// its shape (an author's profile's spans: see core/liguori_excerpts.ts and
// core/poinsot_excerpts.ts) and sent with a little of the text around it,
// forty or so in a request (see excerptRequests) in reading order (so
// "ibid." and "loc. cit." can be read from the one before), to an LLM,
// which reads each excerpt's citations, the authorities' abbreviations
// expanded (the profile's), and leaves out what isn't one. Each is then
// saved as a citation of the block its excerpt is from. Pure functions;
// lib/inline_citations.ts sends the requests.
import type { ORChatMessage, ORResponseFormat } from '../lib/open_router.ts';
import type { Citation, Page } from '../types.ts';
import { FOOTNOTES_FORMAT, type PlacedCitation } from './footnote_extraction.ts';

// An excerpt of a block with a citation in it: its id ("12.3.0": page,
// block's position, its number in the block), and its text
export type Excerpt = { id: string, pageNumber: number, position: number, text: string };

// How an author's citations are found and read: where they are in a
// paragraph's text (its italics marked <i>; plain: the same with its
// italics blanked), the instructions, and the abbreviations of the
// authorities cited most, with their names in full
export type CitationProfile = {
  spans: (text: string, plain: string) => (readonly [number, number])[],
  prompt: string,
  abbreviations: [string, string][],
};

// The text before and after a citation sent with it
const BEFORE = 60;
const AFTER  = 20;

const tagless = (html: string): string => html
  .replace(/<(?!\/?i>)[^>]+>/g, '')
  .replace(/&nbsp;/g, ' ').replace(/&amp;/g, '&').replace(/&lt;/g, '<').replace(/&gt;/g, '>');

// The excerpts of a page's blocks with citations in them: each citation
// found (the profile's spans), with BEFORE and AFTER characters around it,
// those that overlap joined; its italics marked "_"
export const citationExcerpts = (
  pages: Pick<Page, 'pageNumber' | 'blocks'>[], profile: Pick<CitationProfile, 'spans'>,
): Excerpt[] => (
  pages.flatMap((page) => page.blocks.flatMap((block, position) => {
    if (block.label !== 'Text') {
      return [];
    }
    else {
      const text   = tagless(block.html);
      const plain  = text.replace(/<i>.*?<\/i>/gs, (m) => ' '.repeat(m.length));
      const spans  = [...profile.spans(text, plain)].sort((a, b) => a[0] - b[0]);
      const joined = spans.reduce<[number, number][]>((all, [start, end]) => {
        const from = Math.max(0, start - BEFORE);
        const to   = Math.min(text.length, end + AFTER);
        const last = all.at(-1);
        return last !== undefined && from <= last[1]
          ? [...all.slice(0, -1), [last[0], Math.max(last[1], to)]]
          : [...all, [from, to]];
      }, []);

      return joined.map(([from, to], k) => ({
        id:         `${ page.pageNumber }.${ position }.${ k }`,
        pageNumber: page.pageNumber,
        position,
        text:       text.slice(from, to).replace(/<\/?i>/g, '_').replace(/\s+/g, ' ').trim(),
      }));
    }
  }))
);

// A request's excerpts: at most this many, and of at most this many
// characters together
export const MAX_EXCERPTS      = 40;
export const MAX_REQUEST_CHARS = 7000;

// The excerpts in requests, in reading order
export const excerptRequests = (excerpts: Excerpt[]): Excerpt[][] => excerpts.reduce<Excerpt[][]>((all, e) => {
  const last  = all.at(-1);
  const chars = (last ?? []).reduce((n, x) => n + x.text.length, 0);
  return last !== undefined && last.length < MAX_EXCERPTS && chars + e.text.length <= MAX_REQUEST_CHARS
    ? [...all.slice(0, -1), [...last, e]]
    : [...all, [e]];
}, []);

// What the model returns: each excerpt's citations, as a footnote's are
// read (FOOTNOTES_FORMAT's citation)
export type ExcerptAnswer = { excerpts: { id: string, citations: Omit<Citation, 'source' | 'referenceBookId'>[] }[] };

type Schema = { properties: { footnotes: { items: { properties: { citations: object } } } } };

export const EXCERPTS_FORMAT: ORResponseFormat = {
  type:        'json_schema',
  json_schema: {
    name:   'excerpt_citations',
    strict: true,
    schema: {
      type:                 'object',
      additionalProperties: false,
      required:             ['excerpts'],
      properties:           {
        excerpts: {
          type:  'array',
          items: {
            type:                 'object',
            additionalProperties: false,
            required:             ['id', 'citations'],
            properties:           {
              id:        { type: 'string' },
              citations: (FOOTNOTES_FORMAT.json_schema.schema as unknown as Schema)
                .properties.footnotes.items.properties.citations,
            },
          },
        },
      },
    },
  },
};

// A request answered in part, or not at all (its answer cut off), asked
// again as two
export const halves = (excerpts: Excerpt[]): Excerpt[][] => (
  excerpts.length < 2
    ? [excerpts]
    : [excerpts.slice(0, Math.ceil(excerpts.length / 2)), excerpts.slice(Math.ceil(excerpts.length / 2))]
);

// A request's messages: the profile's instructions, and its excerpts
export const excerptMessages = (excerpts: Excerpt[], profile: Pick<CitationProfile, 'prompt'>): ORChatMessage[] => [
  { role: 'system', content: profile.prompt },
  { role: 'user', content: excerpts.map((e) => `[${ e.id }] ${ e.text }`).join('\n') },
];

// The abbreviations listed for the prompt
export const abbreviationList = (abbreviations: [string, string][]): string => (
  abbreviations.map(([abbreviated, who]) => `- ${ abbreviated }: ${ who }`).join('\n')
);

const strip = (name: string): string => name.normalize('NFD').replace(/[\u0300-\u036f]/g, '').toLowerCase().trim();

// The authorities' names in full, by their surnames without accents
// ("sanchez") and as abbreviated ("laym"): the model gives some as cited
// ("Sanchez", "Laym."), others in full; an author's name in full when it's
// one of theirs ("Sanchez", "Tomás Sánchez" -> "Tomás Sánchez"). Not by
// an epithet ("Basil the Great": not "Gregory the Great" too), nor a
// numeral ("Pope Innocent IV": not "Alexander IV"); nor an authority
// described rather than named ("canon law: the Decretals", "the Lateran,
// Florentine ... councils"): none of its names
export const fullNamer = (abbreviations: [string, string][]): (author: string) => string => {
  const names = new Map(abbreviations.flatMap(([abbreviated, who]) => {
    const name    = who.split(/,| \(/)[0]!.trim();
    const words   = strip(name).split(/\s+/);
    const surname = words.includes('the') || /^[ivxlc]+$/.test(words.at(-1)!) ? [] : [words.at(-1)!];
    const also    = [...who.matchAll(/\((\w+)\)/g)].map((m) => strip(m[1]!));
    const cited   = abbreviated.split(/,\s*/).map((a) => strip(a).replace(/\.$/, '')).filter((a) => /^\p{L}{4,}$/u.test(a));
    return /^\p{Lu}/u.test(name) ? [...surname, ...also, ...cited].map((key) => [key, name] as const) : [];
  }));
  return (author) => {
    const key = strip(author).replace(/\.$/, '');
    return names.get(key) ?? names.get(key.split(/\s+/).at(-1) ?? '') ?? author;
  };
};

// The citations of a book's excerpts as answered, each placed in the block
// its excerpt is from, its author's name in full (fullName); an id
// answered that isn't one of the excerpts' is dropped
export const excerptCitations = (
  bookId: string, excerpts: Excerpt[], answer: ExcerptAnswer, fullName: (author: string) => string,
): PlacedCitation[] => {
  const byId = new Map(excerpts.map((e) => [e.id, e]));
  return answer.excerpts.flatMap(({ id, citations }) => {
    const excerpt = byId.get(id);
    return excerpt === undefined ? [] : citations.map((c) => ({
      pageNumber: excerpt.pageNumber,
      position:   excerpt.position,
      citation:   {
        ...c,
        author:          fullName(c.author),
        source:          { bookId, footnoteIdentifier: '', footnotePage: excerpt.pageNumber },
        referenceBookId: null,
      },
    }));
  });
};
