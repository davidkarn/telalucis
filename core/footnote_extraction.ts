// Extracting the citations in an OCR'd book's footnotes with an LLM, a request per page (or per
// batch of pages, see core/footnote_batches.ts): the
// prompt and response format, the insights the model keeps about how works are cited
// (footnote_extraction_insights), and placing each citation in its footnote block. Pure functions;
// cli/commands/process_ocred_books.command.ts makes the requests and saves the results.
import type { ORResponseFormat } from '../lib/open_router.ts';
import type { Citation, CitationLocation, Page, SuryaBlock, SuryaPage } from '../types.ts';
import { strip_tags } from './book_pages.ts';

export const LOCATION_TYPES: CitationLocation['type'][] = [
  'page', 'chapter', 'book', 'volume', 'question', 'article', 'lecture', 'position', 'verse', 'part',
  'bekker number', 'line', 'stephanus number', 'objection', 'sed contra', 'respondeo', 'ad',
  'distinction', 'prose', 'metre', 'prologue', 'thesis', 'epilogue', 'dubium', 'collation', 'sermon',
  'quaestiuncula', 'member', 'particula', 'treatise', 'disputation', 'cause',
];

// An insight with how widely it applies (see INSIGHT_SCORES), score null until scored, and the
// keywords that show it's relevant to a footnote (see insightsForPage): words and abbreviations
// as printed in footnotes that cite what it's about ("P. L.", "Migne", "Sent.")
export type ScoredInsight = { insight: string, score: number | null, keywords: string[] };

// At most this many keywords are kept for an insight
export const MAX_KEYWORDS = 8;

// Keywords shorter than this (once normalized) are dropped: they'd be found in most footnotes
export const MIN_KEYWORD_LENGTH = 3;

// Words in nearly every footnote, which tell no footnotes apart: articles and prepositions (in the
// languages cited: English, German, French, Italian, Latin), locators and citation abbreviations.
// With numbers and roman numerals, a keyword made only of these is dropped (see cleanKeywords), and
// insights aren't grouped by them (see keywordTokens).
export const JUNK_KEYWORD_WORDS = new Set([
  // articles, prepositions, conjunctions
  'the', 'and', 'of', 'in', 'on', 'to', 'for', 'with', 'by', 'from', 'see', 'also',
  'der', 'die', 'das', 'des', 'dem', 'den', 'und', 'von', 'zu', 'zur', 'zum', 'im', 'am', 'bei',
  'le', 'la', 'les', 'du', 'de', 'et', 'en', 'au', 'aux', 'sur', 'par',
  'il', 'lo', 'gli', 'di', 'del', 'della', 'dei', 'delle', 'nel', 'nella',
  'ad', 'ex', 'cum', 'per', 'sub', 'apud',
  // locators
  'page', 'pages', 'pag', 'pp', 'vol', 'vols', 'volume', 'volumes', 'bd', 'band', 'bände', 'tom',
  'tome', 'tomus', 'chapter', 'chapters', 'chap', 'ch', 'cap', 'caput', 'book', 'books', 'lib', 'liber',
  'part', 'pars', 'section', 'sect', 'sec', 'art', 'article', 'articulus', 'qu', 'quaest', 'quaestio',
  'question', 'col', 'cols', 'column', 'line', 'lines', 'verse', 'verses', 'note', 'notes', 'fol',
  'folio', 'ed', 'eds', 'edit', 'edition', 'aufl', 'seite', 'kap', 'heft', 'nr', 'num', 'no',
  // citation abbreviations
  'cit', 'loc', 'op', 'cf', 'cfr', 'conf', 'sqq', 'seq', 'seqq', 'ff', 'supra', 'infra', 'ibid',
  'ibidem', 'id', 'idem', 'ead', 'eadem', 'passim', 'vid', 'vide', 'viz', 'etc', 'sic', 'ann', 'anno',
]);

// Whether a keyword is made only of junk words (see isJunkWord), with single letters among them:
// "vol. 3", "ibid.", "cf. p. 12"; not a siglum of single letters alone ("P. L.")
const isJunkKeyword = (keyword: string): boolean => {
  const words = keywordWords(keyword);
  return words.some(isJunkWord) && words.every((w) => w.length === 1 || isJunkWord(w));
};

// The words of a keyword, as compared (keywordKey's, without punctuation)
const keywordWords = (keyword: string): string[] => (
  keywordKey(keyword).split(/[^\p{L}\p{N}]+/u).filter((w) => w.length > 0)
);

const ROMAN_NUMERAL = /^m{0,4}(cm|cd|d?c{0,3})(xc|xl|l?x{0,3})(ix|iv|v?i{0,3})$/;

// Whether a word of a keyword tells no footnotes apart: one of JUNK_KEYWORD_WORDS, a number, or a
// roman numeral of two or more letters ("II", "XIV"; a single letter could be a siglum's, the "L"
// of "P. L.")
export const isJunkWord = (word: string): boolean => (
  JUNK_KEYWORD_WORDS.has(word) || /^\p{N}+$/u.test(word)
    || (word.length > 1 && ROMAN_NUMERAL.test(word))
);

// Words shorter than this aren't compared when grouping insights: against them nearly everything
// scores high
export const MIN_TOKEN_LENGTH = 3;

// The words of an insight's keywords, as compared when grouping insights ("P. L. Migne, vol. 3" ->
// "migne"): lower case, without punctuation, without junk (see isJunkWord) or short words
export const keywordTokens = (keywords: string[]): string[] => [...new Set(
  keywords.flatMap(keywordWords).filter((w) => w.length >= MIN_TOKEN_LENGTH && !isJunkWord(w))
)];

// How the model gives an insight's keywords
export const INSIGHT_KEYWORDS = `keywords: 1 to ${ MAX_KEYWORDS } distinctive words or abbreviations, as they would be printed in a footnote the insight applies to (author names, titles and their abbreviations, collection sigla: "Migne", "P. L.", "Sent.", "Summa Theol."). Keywords tokens should contain at least four non-punctuation characters. They are used to find the footnotes the insight is relevant to, so each keyword must name something particular: never a common word that appears in most citations, alone or in a keyword, such as articles and prepositions in any language ("the", "der", "die", "de", "et"), locators ("page", "vol.", "volume", "chapter", "Bd.", "art.", "col."), citation abbreviations ("ibid.", "op. cit.", "loc. cit.", "cf.", "cfr.", "sqq.", "supra"), numbers or roman numerals ("III", "34").`;

// How the model scores an insight
export const INSIGHT_SCORES = `A score of 1 is an insight on citations that likely to be relevent for over 50% of academic philosophical and theological works published in the 19th and early 20th century, a score is 2 is one that is likely to be relevent for more than 10% of such sources, 3 for 2%, 4 for 0.5%, and 5 for 0.1% are more obscure and unlikely to be relevent outside of particular works.`;

// Insights scored above this aren't given the model when extracting citations
export const MAX_PROMPT_SCORE = 2;

// What the model returns for one page: each footnote on it, the citations in each footnote, and
// the insights it learned, scored
export type PageFootnotes = {
  // none when insights were left out (see withoutInsights)
  additionalInsights?: { insight: string, score: number, keywords: string[] }[],
  footnotes: {
    identifier: string,
    citations: {
      author: string,
      title: string,
      // the collection a work is in, and the issue of it, or null (see
      // footnotesPrompt); absent from answers saved before they were asked for
      collection?: string | null,
      issue?: string | null,
      location: string,
      raw: string,
      locationsCited: CitationLocation[][],
    }[],
  }[],
};

export const FOOTNOTES_FORMAT: ORResponseFormat = {
  type:        'json_schema',
  json_schema: {
    name:   'page_footnotes',
    strict: true,
    schema: {
      type:                 'object',
      additionalProperties: false,
      required:             ['footnotes', 'additionalInsights'],
      properties:           {
        additionalInsights: {
          type:  'array',
          items: {
            type:                 'object',
            additionalProperties: false,
            required:             ['insight', 'score', 'keywords'],
            properties:           {
              insight:  { type: 'string' },
              score:    { type: 'integer', enum: [1, 2, 3, 4, 5] },
              keywords: { type: 'array', items: { type: 'string' } },
            },
          },
        },
        footnotes: {
          type:  'array',
          items: {
            type:                 'object',
            additionalProperties: false,
            required:             ['identifier', 'citations'],
            properties:           {
              identifier: { type: 'string' },
              citations:  {
                type:  'array',
                items: {
                  type:                 'object',
                  additionalProperties: false,
                  required:             [
                    'author', 'title', 'collection', 'issue', 'location', 'raw', 'locationsCited',
                  ],
                  properties: {
                    author:         { type: 'string' },
                    title:          { type: 'string' },
                    collection:     { type: ['string', 'null'] },
                    issue:          { type: ['string', 'null'] },
                    location:       { type: 'string' },
                    raw:            { type: 'string' },
                    locationsCited: {
                      type:  'array',
                      items: {
                        type:  'array',
                        items: {
                          type:                 'object',
                          additionalProperties: false,
                          required:             ['rawLabel', 'type', 'values'],
                          properties:           {
                            rawLabel: { type: 'string' },
                            type:     { type: 'string', enum: LOCATION_TYPES },
                            values:   { type: 'array', items: { type: 'integer' } },
                          },
                        },
                      },
                    },
                  },
                },
              },
            },
          },
        },
      },
    },
  },
};

// The system prompt for extracting one page's citations. insights: those to give the model (see
// insightsForPage), or null for none. It asks for at most 2 new insights a page, each about an abbreviation, title or
// numbering printed in the footnotes: asked more loosely, the model gives general remarks about
// citations, and told it may give none, it gives none.
const ONE_PAGE = `You extract bibliographic citations from the footnotes of one page of a scanned book.
The footnotes are OCR output as HTML, in reading order. Return every footnote on the page, in order:
`;

const SEVERAL_PAGES = `You extract bibliographic citations from the footnotes of several consecutive pages of a
scanned book. Each page's footnotes are OCR output as HTML, in reading order, inside <page number="N">
... </page>. Return every footnote on every page, in order:

- page: the number of the <page> the footnote is on.
`;

// The prompt's part on insights: those given (see insightsForPage), and the
// new ones asked for
const insightsPart = (insights: string[]) => `
    Following is a list of insights that will assist with recognizing cited works and their location parts:

${ insights.map((insight) => '    - ' + insight).join('\n') }

In 'additionalInsights', record up to 2 facts from this page's footnotes that do not occur in the list of insights above, and that would help read citations on
    other pages, each about something printed in these footnotes and what it stands for:
    - an abbreviation of an author, title, edition or collection and what it expands to
      ("In II. L. Sent." is St. Thomas's commentary on the second book of Lombard's Sentences; "PG" is Migne's
      Patrologia Graeca, cited by volume and column)
    - how a cited work is divided and numbered ("Chronicon" of Theophanes, cited by the year of the world)
    Each must name the abbreviation, title or locator as printed. Not general facts about how citations or footnotes
    are written, nor anything about the authors, the subject or the language, nor what the insights above already say.
    Give each insight ${ INSIGHT_SCORES }
    Give each its ${ INSIGHT_KEYWORDS }
`;

// insights: null to leave insights out, neither given nor asked for (with a
// response format without them, see withoutInsights). pages: whether the
// footnotes of several pages are given at once (see core/footnote_batches.ts),
// each in a <page> element
export const footnotesPrompt = (insights: string[] | null, pages = false) => `${ pages ? SEVERAL_PAGES : ONE_PAGE }
- identifier: the footnote's marker as printed ("12", "*", "†"), without <sup> tags. A footnote that
  continues from the previous page has no marker: use "".
- citations: one entry per work the footnote cites (none if it cites nothing):
  - author: the author as written ("Pohle-Preuss", "St. Thomas"). For the Bible use "Bible". When no
    author is written but the work's author is known, give it: the pope who issued an encyclical or
    other papal document ("Rerum Novarum" -> "Pope Leo XIII"; by its date when it isn't named: a
    document of December 18, 1903 is Pope Pius X's).
  - title: the work's title, without edition or location ("Christology", "Summa Theologica"). For the
    Bible, the book ("2 Corinthians"). For "Ibid." or "op. cit.", use the author and title of the work it
    refers back to when that appears earlier in these footnotes; otherwise leave author and title as written.
    For an article, the article's title, or the entry's in a dictionary; "" when only the collection is
    named ("Amer. Cath. Quar. Rev., vol. xiv. p. 601"). A document named only by its date in a
    collection of documents, such as the Acta Sanctae Sedis, is found by that date: give the date
    ("December 18, 1903. Acta S. Sedis, Vol. XXXVI, p. 339" -> "December 18, 1903").
  - collection: the long-running collection the work is in, with its name in full and corrected
    ("Amer. Cath. Quar. Rev." -> "American Catholic Quarterly Review", "Actu Sancta Solis" -> "Acta
    Sanctae Sedis"), or null when there is none. A collection is issued in volumes or numbers, each
    with its own pages or columns, holding works by many authors: journals, reviews and newspapers
    ("Theological Studies", "La Croix"), collections of documents ("Acta Sanctae Sedis", "Bullarium
    Romanum", "Acta Sanctorum"), series of texts ("Patrologia Latina", "Patrologia Graeca", "Corpus
    Scriptorum Ecclesiasticorum Latinorum", "Monumenta Germaniae Historica, Scriptores", "Corpus
    Catholicorum"), dictionaries and encyclopedias of signed articles ("Dictionnaire de théologie
    catholique", "Kirchen-Lexikon", "Catholic Encyclopedia"), proceedings of a recurring congress, and
    Festschriften ("Mélanges Mandonnet"). Not a work's own volumes, nor one author's collected works.
    For Migne and other series of texts, the author and title are the work's, from the citation it
    accompanies ("Augustine, De Trin. VI, 2 (PL 42, 925)" -> a second citation, author "Augustine",
    title "De Trinitate", collection "Patrologia Latina", issue "42", location "925"); "" when not given.
  - issue: the volume, number or date of the collection cited, as written ("Vol. XXXVI", "3 (1942)",
    "XXIX (April, 1955)", "October 16, 1906", "t. iii."); for "Ibid." the issue cited before; null
    when there is no collection or none is given.
  - location: the part of the work cited, as written ("Vol. I, pp. 33 sqq.", "qu. 13, art. 9"),
    without the collection and issue: in a collection, the place within the issue ("Theological
    Studies 2 (1941) 451-480" -> "451-480"; "PL 194, 1171BC" -> "1171BC").
  - raw: the citation's full text as printed, without HTML tags.
  - locationsCited: the location as groups of {rawLabel, type, values}. Start a new group for each
    separately cited place ("Bk II ch 1-3, also Bk III ch 5" -> two groups). rawLabel is the printed
    locator ("Vol. IV", "ch 1-3", "pp. 33 sqq"). values are integers: convert Roman numerals, expand ranges
    ("1-3" -> [1, 2, 3], "sqq" adds nothing). Types: ${ LOCATION_TYPES.join(', ') }. Use "position" for §,
    n., col., and other locators without a matching type; "thesis" for thes.; "prologue" and "epilogue"
    for a work's prologue or epilogue, valued 1 unless numbered. For the Bible, a "book" entry whose value is
    the book's position in the Catholic (Douay) canon (1-73), then "chapter" and "verse". In a
    collection, only the places within the issue: not the issue's volume or number.
${ insights === null ? '' : insightsPart(insights) }`;

// A response format without additionalInsights, for a prompt without insights
// (see footnotesPrompt)
export const withoutInsights = (format: ORResponseFormat): ORResponseFormat => {
  const out    = structuredClone(format);
  const schema = out.json_schema.schema as unknown as {
    required: string[], properties: Record<string, unknown>,
  };

  schema.required = schema.required.filter((r) => r !== 'additionalInsights');
  delete schema.properties['additionalInsights'];
  return out;
};

// Whether an insight with this score is given the model: scored up to MAX_PROMPT_SCORE, or not
// scored yet (saved before scores)
export const isGivenToModel = (score: number | null): boolean => (
  score === null || score <= MAX_PROMPT_SCORE
);

// Insights most widely applying first (score 1), then those not scored yet, each score's in the
// order given
export const byScore = <I extends ScoredInsight>(insights: I[]): I[] => (
  insights
    .map((insight, order) => ({ insight, order }))
    .sort((a, b) => (
      (a.insight.score ?? Infinity) - (b.insight.score ?? Infinity) || a.order - b.order
    ))
    .map(({ insight }) => insight)
);

// The insights to give the model, in the order to give them
export const insightsForPrompt = (insights: ScoredInsight[]): string[] => (
  byScore(insights.filter((i) => isGivenToModel(i.score))).map((i) => i.insight)
);

// A keyword as compared: case, spacing and character forms ignored
export const keywordKey = (keyword: string): string => (
  keyword.normalize('NFKC').toLowerCase().replace(/\s+/g, ' ').trim()
);

// An insight's keywords as kept: without repeats (by keywordKey), ones too short to tell footnotes
// apart, or ones made only of junk words ("vol. 3", "ibid.", "cf. p."; see isJunkWord), at most
// MAX_KEYWORDS, trimmed, in order. A siglum of short words is kept ("P. L.").
export const cleanKeywords = (keywords: string[]): string[] => {
  const seen = new Set<string>();

  return keywords
    .map((k) => k.replace(/\s+/g, ' ').trim())
    .filter((k) => {
      const key = keywordKey(k);
      if (key.length < MIN_KEYWORD_LENGTH || seen.has(key) || isJunkKeyword(k)) {
        return false;
      }
      else {
        seen.add(key);
        return true;
      }
    })
    .slice(0, MAX_KEYWORDS);
};

const escapeRegExp = (s: string) => s.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');

// Whether a keyword is in a text (normalized as by keywordKey): as a whole word or words, not part
// of a longer one ("Sent." in "Sent. I, d. 3" but not in "Sentences"; "Aug" not in "August").
// Spacing after an abbreviation's dot doesn't matter ("P. L." is in "P.L. 34").
export const hasKeyword = (text: string, keyword: string): boolean => {
  const key = keywordKey(keyword).replace(/\. /g, '.');

  if (key.length < MIN_KEYWORD_LENGTH) {
    return false;
  }
  else {
    const pattern = escapeRegExp(key)
      .replace(/\\\.(?!$)/g, '\\.\\s*')
      .replace(/ /g, '\\s+');
    return new RegExp(`(?<![\\p{L}\\p{N}])${ pattern }(?![\\p{L}\\p{N}])`, 'u')
      .test(keywordKey(text));
  }
};

// The insights to give the model for a page whose footnotes' text is `footnoteText`: those given
// for every page (`given`, as insightsForPrompt orders them), then those of `all` with a keyword
// in the text, however they're scored, the most widely applying first; each once
export const insightsForPage = (
  given: ScoredInsight[], all: ScoredInsight[], footnoteText: string
): string[] => {
  const always  = [];
  const shown   = new Set(always.map(insightKey));
  const matched = byScore(all.filter((i) => (
    !shown.has(insightKey(i.insight))
      && i.score <= 2
      && i.keywords.some((k) => hasKeyword(footnoteText, k))
  ))).slice(0, 20);

  return [...always, ...removeDuplicateInsights(matched).map((i) => i.insight)];
};

// The insights the model learned on a page, their keywords cleaned (see cleanKeywords)
export const learnedInsights = (result: PageFootnotes): ScoredInsight[] => (
  (result.additionalInsights ?? []).map(({ insight, score, keywords }) => ({
    insight, score, keywords: cleanKeywords(keywords),
  }))
);

// A page's footnotes' text, without HTML: what insights' keywords are looked for in (see
// insightsForPage)
export const footnoteText = (page: SuryaPage): string => strip_tags(footnoteHtml(page));

// What's read of a page to extract its footnotes' citations: surya's page, or
// one rebuilt from the page's saved blocks (see core/footnote_training.ts)
export type FootnotePage = {
  page: number,
  blocks: Pick<SuryaBlock, 'label' | 'html' | 'reading_order'>[],
};

// A page's Footnote blocks' HTML, in reading order: what the model is given
export const footnoteHtml = (page: FootnotePage) => (
  page.blocks
    .filter((b) => b.label === 'Footnote')
    .sort((a, b) => a.reading_order - b.reading_order)
    .map((b) => b.html)
    .join('\n')
);

// The citations of a page's footnotes as the model returned them. source.footnotePage is the scan
// page (SuryaPage.page); referenceBookId is left null for find-and-queue-cited-books to fill.
export const pageCitations = (
  bookId: string, page: number, result: PageFootnotes
): Citation[] => (
  result.footnotes.flatMap((footnote) => footnote.citations.map((c) => ({
    source: {
      bookId,
      footnoteIdentifier: footnote.identifier,
      footnotePage:       page,
    },
    referenceBookId: null,
    author:          c.author,
    title:           c.title,
    collection:      c.collection ?? null,
    issue:           c.issue ?? null,
    location:        c.location,
    raw:             c.raw,
    locationsCited:  c.locationsCited,
  })))
);

// Two insights are the same when they differ only in case, spacing, quote style or trailing
// punctuation
export const insightKey = (insight: string) => (
  insight
    .normalize('NFKC')
    .toLowerCase()
    .replace(/[‘’`]/g, "'")
    .replace(/[“”]/g, '"')
    .replace(/\s+/g, ' ')
    .replace(/[\s.;:,!]+$/, '')
    .trim()
);

// Insights without repeats, keeping the first of each (its spelling and score), in order; blank
// insights are dropped
export const removeDuplicateInsights = (insights: ScoredInsight[]): ScoredInsight[] => {
  const seen = new Set<string>();

  return insights.filter(({ insight }) => {
    const key = insightKey(insight);
    if (key.length === 0 || seen.has(key)) {
      return false;
    }
    else {
      seen.add(key);
      return true;
    }
  });
};

// The insights learned that aren't among those saved already (by insightKey), without repeats
export const newInsights = (learned: ScoredInsight[], saved: string[]): ScoredInsight[] => {
  const existing = new Set(saved.map(insightKey));
  return removeDuplicateInsights(learned).filter((i) => !existing.has(insightKey(i.insight)));
};

// The Footnote block a citation belongs to: the one on its page where its marker starts a footnote
// ("<sup>12</sup>", or "12 " at the start of a line; a symbol may run into the text: "*Abelard"),
// else, for a footnote continued from the page before (no marker), the page's first Footnote
// block. blocks: the page's, in reading order.
export const footnoteBlockFor = <B extends { html: string }>(
  blocks: B[], identifier: string
): B | undefined => {
  if (identifier.length > 0) {
    const marker = identifier.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');
    const sup    = new RegExp('<sup>\\s*' + marker + '\\s*</sup>');
    // a number is set off from the text ("1" isn't the start of "12"); a symbol needn't be;
    // either may be in parentheses or brackets ("(1)", Migne's)
    const after = /[\p{L}\p{N}]/u.test(identifier) ? '[\\s.)\\]]' : '';
    const line  = new RegExp('(^|\\n)\\s*[([]?' + marker + after);

    return blocks.find((b) => (
      sup.test(b.html) || line.test(strip_tags(b.html.replace(/<\/p>|<br\s*\/?>/gi, '\n')))
    ));
  }
  else {
    return blocks[0];
  }
};

// A citation in the footnote block at `position` among its page's blocks (as the book's pages are
// saved, see BookActions.saveBook in model/books.ts)
export type PlacedCitation = { pageNumber: number, position: number, citation: Citation };

// Each citation in its footnote block (see footnoteBlockFor) among the book's pages, and those
// whose page has no block with their marker
export const placeCitations = (
  pages: Page[], citations: Citation[]
): { placed: PlacedCitation[], unplaced: Citation[] } => {
  const footnotes = new Map(pages.map((p) => [
    p.pageNumber,
    p.blocks.flatMap((b, position) => (
      b.label === 'Footnote'
        ? [{ position, html: b.html }]
        : []
    )),
  ]));

  return citations.reduce<{
    placed: PlacedCitation[],
    unplaced: Citation[]
  }>(
    (out, citation) => {
      const page  = citation.source.footnotePage;
      const block = footnoteBlockFor(
        footnotes.get(page) ?? [],
        citation.source.footnoteIdentifier
      );

      return block === undefined
        ? { ...out, unplaced: [...out.unplaced, citation] }
        : { ...out,
            placed: [
              ...out.placed,
              { pageNumber: page, position: block.position, citation }
            ] };
    },
    { placed: [], unplaced: [] }
  );
};
