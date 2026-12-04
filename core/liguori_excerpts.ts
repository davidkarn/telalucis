// The citations in St. Alphonsus Liguori's own text (see core/liguori_works.ts),
// not in footnotes but inline, in its paragraphs: "Ità Less. lib. 2 c. 11 d.
// 21. Bon. d. 1 q. 3 p. 2.", "Sanch. de Matrim. t. 2. l. 7. d. 72. n. 5",
// "S. Th. 2. 2 q. 104 art. 5". The Gauthier edition prints them in italics.
// Each is found by its shape (citationExcerpts: an italic run with a locator
// in it, "l. 2", "n. 5", "loc. cit."; or an abbreviated name before one, in
// plain text) and sent with a little of the text around it, forty or so in a
// request (see
// excerptRequests) in reading order (so "ibid." and "loc. cit." can be read from
// the one before), to an LLM, which reads each excerpt's citations, his
// authorities' abbreviations expanded (see ABBREVIATIONS), and leaves out
// what isn't one ("Art. 444." of a code, a date). Each is then saved as a
// citation of the block its excerpt is from. Pure functions; the CLI's
// import-liguori --citations sends the requests.
import type { ORChatMessage, ORResponseFormat } from '../lib/open_router.ts';
import type { Citation, Page } from '../types.ts';
import { FOOTNOTES_FORMAT, type PlacedCitation } from './footnote_extraction.ts';

// An excerpt of a block with a citation in it: its id ("12.3.0": page,
// block's position, its number in the block), and its text
export type Excerpt = { id: string, pageNumber: number, position: number, text: string };

// A locator: "l. 2", "lib. 3", "c. 11", "n. 5", "q. 104", "art. 5", "tr. 1",
// "d. 72", "disp. 3", "dub. 2", "p. 2", "t. 2", "sect. 4", "§ 2", "dist.
// 18"; "loc. cit.", "ibid."
const LOCATOR = /\b(?:l|lib|c|cap|n|num|q|art|a|tr|tract|d|disp|dub|p|part|t|tom|sect|s|v|dist|in)\.?\s*\d|§\s*\d|\b(?:loc\.|ibid|cit\.)/i;

// An abbreviated name and a locator after it, in plain text: "Sanchez 2.
// mor. c. 12", "Laym. l. 1 tr. 1 c. 5 n. 2"
const PLAIN = /\b[A-Z][a-z]{2,9}\.?\s*(?:(?:\d+|[a-z]{1,6})\.\s*){0,2}(?:l|lib|c|n|q|tr|d|disp|p|t)\.\s*\d[\w\s.,§]{0,40}/g;

// The text before and after a citation sent with it
const BEFORE = 60;
const AFTER  = 20;

const tagless = (html: string): string => html
  .replace(/<(?!\/?i>)[^>]+>/g, '')
  .replace(/&nbsp;/g, ' ').replace(/&amp;/g, '&').replace(/&lt;/g, '<').replace(/&gt;/g, '>');

// The excerpts of a page's blocks with citations in them: each citation
// found, with BEFORE and AFTER characters around it, those that overlap
// joined; its italics marked "_"
export const citationExcerpts = (pages: Pick<Page, 'pageNumber' | 'blocks'>[]): Excerpt[] => (
  pages.flatMap((page) => page.blocks.flatMap((block, position) => {
    if (block.label !== 'Text') {
      return [];
    }
    else {
      const text   = tagless(block.html);
      const plain  = text.replace(/<i>.*?<\/i>/gs, (m) => ' '.repeat(m.length));
      const spans  = [
        ...[...text.matchAll(/<i>(.*?)<\/i>/gs)]
          .filter((m) => LOCATOR.test(m[1]!))
          .map((m) => [m.index!, m.index! + m[0].length] as const),
        ...[...plain.matchAll(PLAIN)].map((m) => [m.index!, m.index! + m[0].length] as const),
      ].sort((a, b) => a[0] - b[0]);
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

// The authorities Liguori cites most, as he abbreviates them
export const ABBREVIATIONS: [string, string][] = [
  ['S. Th., D. Th., S. Thom., Angel.', 'Thomas Aquinas (Summa Theologiae: "2. 2 q. 104 art. 5" is II-II, q. 104, a. 5; "1. 2" is I-II; "3 p." the Tertia Pars)'],
  ['Laym.', 'Paul Laymann, Theologia Moralis'], ['Salm.', 'Salmanticenses, Cursus Theologiae Moralis'],
  ['Bus., Busemb.', 'Hermann Busenbaum, Medulla Theologiae Moralis'], ['Bon., Bonac.', 'Martino Bonacina'],
  ['Croix, Lacroix', 'Claude Lacroix, Theologia Moralis'], ['Less.', 'Leonardus Lessius, De Justitia et Jure'],
  ['Sanch.', 'Tomás Sánchez (de Matrim.: De Sancto Matrimonii Sacramento; in Dec.: Opus Morale in Praecepta Decalogi)'],
  ['Suar.', 'Francisco Suárez'], ['Pal., Palaus', 'Ferdinand de Castro Palao, Opus Morale'],
  ['Lugo, Card. de Lugo', 'Juan de Lugo'], ['Viva', 'Domenico Viva'], ['Roncag., Ronc.', 'Felix Potestas Roncaglia'],
  ['Elbel.', 'Benjamin Elbel, Theologia Moralis'], ['Spor.', 'Patritius Sporer, Theologia Moralis'],
  ['Holzm.', 'Holzmann, Theologia Moralis'], ['Az., Azor.', 'Juan Azor, Institutiones Morales'],
  ['Tol.', 'Francisco de Toledo'], ['Fill.', 'Vincenzo Filliucci, Quaestiones Morales'],
  ['Dian.', 'Antonino Diana, Resolutiones Morales'], ['Tamb.', 'Tommaso Tamburini'],
  ['Conc.', 'Daniele Concina, Theologia Christiana'], ['Cont. Tourn.', 'Continuator of Tournely'],
  ['Habert.', 'Louis Habert'], ['Wigandt', 'Martin Wigandt'], ['Molin.', 'Luis de Molina'],
  ['Vasq.', 'Gabriel Vázquez'], ['Valent.', 'Gregorio de Valencia'], ['Sylv.', 'Sylvester Prierias, Summa Sylvestrina'],
  ['Nav.', 'Martín de Azpilcueta (Navarrus)'], ['Cajet., Cajet. Sum.', 'Cajetan'],
  ['Trid., Conc. Trid.', 'Council of Trent ("Sess. 24 c. 12 de Ref.")'],
  ['Bulla Coenae, Bull.', 'papal bulls; Ben. XIV, Bened. XIV: Benedict XIV (de Syn.: De Synodo Dioecesana)'],
  ['c. ... de ..., cap. ..., l. ... ff., Cod.', 'canon law (Decretals, Decretum: "c. Omnis utriusque, de Poen.") and civil law (Digest "ff.", Code)'],
];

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

const PROMPT = `You read the citations in excerpts of St. Alphonsus Liguori's Theologia Moralis (and his other moral works): Latin text of the 18th century, OCR'd, the authorities he cites marked _in italics_ where the edition prints them so. The excerpts are in reading order.

For each excerpt, list every work it cites, with its place: an author's work ("Laym. l. 1 tr. 1 c. 5 n. 2"), Scripture ("Matth. 5. 28"), Aquinas ("S. Th. 2. 2 q. 104 art. 5"), a council, a papal bull, canon or civil law. An author named alone, with no place ("Suar. Laym. etc."), is cited too: give his work as the title if you know it, else an empty title, and an empty location.

Leave out:
- Liguori's references to his own work ("ut dixi n. 45", "V. infra lib. 5 n. 12", "supra n. 120", "Vide dicenda l. 7 n. 302");
- what isn't a citation: a number of the text's own paragraphs, a date ("28. Febr."), a sum of money, an article of a code numbered on its own ("Art. 444.");
- "ibid.", "loc. cit." or "l. c." when the work it refers to isn't in this excerpt or the one before; when it is, cite that work again with this place.

For each citation:
- author: the author's name in full, as usually given in English ("Paul Laymann", "Thomas Aquinas"); for Scripture "Bible"; for a council its name ("Council of Trent"); for canon or civil law "Corpus Juris Canonici" or "Corpus Juris Civilis".
- title: the work's title in full where you know it ("Theologia Moralis", "Summa Theologiae", "De Sancto Matrimonii Sacramento"); for Scripture the book's name ("Matthew"); else as cited.
- collection, issue: null.
- location: the place as cited ("l. 1 tr. 1 c. 5 n. 2"); for Aquinas's Summa Theologiae, in the standard form instead: "I-II, q. 94, a. 1", "II-II, q. 104, a. 5, ad 3", "III, q. 80, a. 4", "Suppl., q. 41, a. 1".
- raw: the citation's own text, exactly as in the excerpt, without the underscores.
- locationsCited: its parts, in order: l./lib. a book, tr. a treatise, c./cap. a chapter, d./disp./dub. a dubium for "dub.", else a part, q. a question, art. an article, p./punct./sect./§ a part, n./num. a position, t./tom. a volume, dist. a distinction, a verse of Scripture a verse. For Aquinas's Summa: the part as a part (I = 1, I-II = 2, II-II = 3, III = 4), then question and article.

The abbreviations of the authorities he cites most:
${ ABBREVIATIONS.map(([abbreviated, who]) => `- ${ abbreviated }: ${ who }`).join('\n') }

Answer with every excerpt's id, in order, and its citations ([] for none).`;

// A request answered in part, or not at all (its answer cut off), asked
// again as two
export const halves = (excerpts: Excerpt[]): Excerpt[][] => (
  excerpts.length < 2
    ? [excerpts]
    : [excerpts.slice(0, Math.ceil(excerpts.length / 2)), excerpts.slice(Math.ceil(excerpts.length / 2))]
);

// A request's messages: the instructions, and its excerpts
export const excerptMessages = (excerpts: Excerpt[]): ORChatMessage[] => [
  { role: 'system', content: PROMPT },
  { role: 'user', content: excerpts.map((e) => `[${ e.id }] ${ e.text }`).join('\n') },
];

// The authorities' names in full (ABBREVIATIONS'), by their surnames
// without accents ("sanchez"): the model gives some as cited ("Sanchez",
// "Laym."), and others in full
const strip = (name: string): string => name.normalize('NFD').replace(/[\u0300-\u036f]/g, '').toLowerCase().trim();

const FULL_NAMES = new Map(ABBREVIATIONS.flatMap(([abbreviated, who]) => {
  const name    = who.split(/,| \(/)[0]!.trim();
  const surname = strip(name).split(/\s+/).at(-1)!;
  const also    = [...who.matchAll(/\((\w+)\)/g)].map((m) => strip(m[1]!));
  const cited   = abbreviated.split(/,\s*/).map((a) => strip(a).replace(/\.$/, '')).filter((a) => /^\p{L}{4,}$/u.test(a));
  return [surname, ...also, ...cited].map((key) => [key, name] as const);
}));

// An author's name in full, when it's one of ABBREVIATIONS' authorities
// ("Sanchez", "Tomás Sánchez", "Laym." -> "Tomás Sánchez", "Paul Laymann")
export const fullName = (author: string): string => {
  const key = strip(author).replace(/\.$/, '');
  return FULL_NAMES.get(key) ?? FULL_NAMES.get(key.split(/\s+/).at(-1) ?? '') ?? author;
};

// The citations of a book's excerpts as answered, each placed in the block
// its excerpt is from; an id answered that isn't one of the excerpts' is
// dropped
export const excerptCitations = (bookId: string, excerpts: Excerpt[], answer: ExcerptAnswer): PlacedCitation[] => {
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
