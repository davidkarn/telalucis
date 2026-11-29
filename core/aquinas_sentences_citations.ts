// Citations of Aquinas's commentary on the Sentences (Scriptum super
// Sententiis), and its places as the collection cites it (see
// book_importers' aquinas works, core/aquinas_works.ts): book, distinction,
// question, article ("In I Sent., d. 3, q. 2, a. 3 ad 3", "IV Sent., d. 8, a.
// 3", "I. Sent. 36. 2. 3 ad 2", "II Sent., I, 1, 3"), and its prologue's
// questions and articles ("In I Sent., Prol., q. 1, a. 4"). The places
// cited are kept whether or not a page of the work is: the translation held
// has only some of it. Pure functions; core/citation_relinking.ts links them.
import { quaracchiPlace, sentencesBook } from './bonaventure_citations.ts';
import { AQUINAS_AUTHOR } from './citation_authors.ts';
import { AQUINAS } from './medieval_citations.ts';
import type { CitationPart } from './summa_thml.ts';

export const AQUINAS_SENTENCES_ID = 'aquinas-commentary-on-the-sentences';

// "In I Sent.", "IV Sent.", "Sententiarum", "Scriptum super Sententiis",
// "Commentary on the Sentences", "Commentary on I Sentences"
const SENTENCES_TITLE = /^(?:(?:in|on|super)\s+)?(?:(?:[1-4]|i{1,3}|iv)\.?\s*)?(?:lib(?:rum)?\.?\s*)?sent|^scriptum|^comm(?:entary|ent\.?)?\s+(?:on|in)\s+(?:the\s+)?(?:(?:[1-4]|i{1,3}|iv|first|second|third|fourth)\.?\s+(?:book\s+of\s+the\s+)?)?sent/i;

// Whether a citation is of Aquinas's commentary on the Sentences: his (as
// citation_authors.ts names him, or "St. Thomas", "S. Thom.") under its
// title; not one of Bonaventure's by the Quaracchi volume and page ("IV.
// 993b") given his name in error
export const isAquinasSentencesCitation = (
  c: { author: string, title: string, location: string, raw: string },
): boolean => (
  (AQUINAS.test(c.author.trim()) || c.author.trim() === AQUINAS_AUTHOR)
    && SENTENCES_TITLE.test(c.title.trim())
    && quaracchiPlace(`${ c.location } ${ c.raw }`) === undefined
);

const ROMAN: Record<string, number> = { i: 1, v: 5, x: 10, l: 50 };

const numberOf = (s: string): number | undefined => {
  if (/^\d+$/.test(s)) {
    return Number(s);
  }
  else if (/^un/i.test(s)) {
    // "a. un." (unicus): the only one
    return 1;
  }
  else if (/^[ivxl]+$/i.test(s)) {
    return [...s.toLowerCase()].reduce((sum, l, i, all) => {
      const v = ROMAN[l]!;
      return sum + (v < (ROMAN[all[i + 1] ?? ''] ?? 0) ? -v : v);
    }, 0);
  }
  else {
    return undefined;
  }
};

const LABELS: [RegExp, string][] = [
  [/^(?:d|dist|distinct\w*)$/i, 'distinction'],
  [/^(?:q|qu|quaest\w*|quest\w*)$/i, 'question'],
  [/^(?:a|art|artic\w*)$/i, 'article'],
];

// Where a place's divisions end: the reply to an objection ("ad 3"), the
// body ("c.", "corp.", "Resp."), a subquestion ("qa. 1", "sol. 1"), the
// edition's page ("(p. 834", "Mandonnet edition")
const END = /\b(?:ad|c|corp|resp|sol|qa|qc|qla|qua|quaestiunc\w*|arg|obj|n)\b\.?|\(|\bp\.\s*\d|\bed(?:ition|\.)/i;

// One place, from its text: its divisions labelled, and its bare numbers in
// order (distinction, question, article: "36. 2. 3", "d. 26, 2. 1"); a
// leading book number ("IV, d. 30", "2 d. 26") before them
const placeOf = (text: string): { book?: number, prologue: boolean, parts: CitationPart[] } => {
  const end      = text.search(END);
  const place    = end < 0 ? text : text.slice(0, end);
  const prologue = /\bpro(?:l|oem|em)/i.test(place);
  // "IV, d. 30", "2 d. 26", "I. Sent. 36"
  const lead   = place.match(/^\s*(?:in\s+)?(IV|I{1,3}|[1-4])\b\.?,?\s*(?:sent\w*\.?,?\s*)?(?=d\b|dist|\d|prol|pro[eo]m)/i);
  const rest   = lead === null ? place : place.slice(lead[0].length);
  const tokens = [...rest.matchAll(/([a-z]+)\.?\s*(\d+|\b[ivxl]+\b|un\w*)|(\d+|\b[ivxl]+\b)/gi)];

  // each number its label's division, or (bare) the one after the one before
  const types                 = prologue ? ['question', 'article'] : ['distinction', 'question', 'article'];
  const parts: CitationPart[] = [];
  for (const t of tokens) {
    const type  = t[1] === undefined ? undefined : LABELS.find(([p]) => p.test(t[1]!))?.[1];
    const value = numberOf(t[2] ?? t[3] ?? '');
    const last  = parts.length === 0 ? -1 : types.indexOf(parts.at(-1)!.type);
    const next  = t[1] === undefined ? types[last + 1] : type;

    if (value !== undefined && next !== undefined && types.indexOf(next) > last) {
      parts.push({ type: next, value });
    }
  }

  const book = lead === null ? undefined : numberOf(lead[1]!);
  return { ...(book === undefined ? {} : { book }), prologue, parts };
};

// The book given before a distinction in a citation's text: "(I, d. 19, 1.
// 1)", "II d. 15"
const bookBefore = (raw: string): number | undefined => {
  const m = raw.match(/(?:^|[\s(,;])(IV|I{1,3}|[1-4])\.?,?\s*d(?:ist)?\.\s*(?:\d|[ivxl])/i);
  return m === null ? undefined : numberOf(m[1]!);
};

// The places in the commentary a citation cites: book, then distinction,
// question and article as given, from its distinction (or, of a book's
// prologue, its question and article: the first book's prologue, the
// work's, without its book, as the work's pages have it). Places after a
// semicolon take what they leave out from the one before ("a. 3, ad 9; a.
// 4, ad 5"). [] when no book or no distinction of it is read.
export const aquinasSentencesPlaces = (
  c: { title: string, location: string, raw: string },
): CitationPart[][] => {
  const location                 = c.location.trim().length > 0 ? c.location : c.raw.replace(/^.*?\bsent\w*\.?,?/i, '');
  const places: CitationPart[][] = [];
  let before: { book: number, prologue: boolean, parts: CitationPart[] } | undefined;

  for (const segment of location.split(';')) {
    const read = placeOf(segment);
    const book = read.book ?? sentencesBook(c.title, c.raw) ?? before?.book ?? bookBefore(c.raw);
    // the divisions left out, from the place before (a question's article)
    const kept  = before === undefined || read.parts.length === 0 ? [] : before.parts.filter((p) => (
      ['distinction', 'question', 'article'].indexOf(p.type)
        < ['distinction', 'question', 'article'].indexOf(read.parts[0]!.type)
    ));
    const parts = [...kept, ...read.parts];

    // a question without its distinction is a prologue's, or of another work
    const whole = parts[0]?.type === 'distinction' || read.prologue || before?.prologue === true;

    if (book !== undefined && parts.length > 0 && whole) {
      const prologue = read.prologue || (before?.prologue === true && read.parts[0]?.type !== 'distinction');
      places.push(prologue && book === 1 ? parts : [{ type: 'book', value: book }, ...parts]);
      before = { book, prologue, parts };
    }
  }
  return places;
};
