// Linking citations of St. Albert the Great to his works in Borgnet's edition
// (see core/albert_works.ts): by its volume and page ("Op. omnia [ed.
// Borgnet] 28. 46b", "Borgnet edition: XXVII, 408"), pointed at the work on
// that page, whatever its title; or, of the Commentary on the Sentences, by
// its book, distinction, article and quaestiuncula ("III. Sent. d. 3. a.
// 14", "In 3 Sent. d. 26, a. 2, ad 8", "III Sent. 3. 4."), pointed at the
// volume with that distinction (the first and fourth books are in two), at
// its place as far as a page has it. A commentary's footnotes cite the
// distinction they're on as "hic" ("B. Albert., hic a. 4"): its book and
// distinction are the page's (commented). His Summae likewise, by part,
// question, member, article and particula ("S. th. II, tr. 1, q. 4, m. 2, a.
// 5", "Summa de Creaturis 2a q. 70 a. 5"; the treatise left out, the
// questions being numbered through a part), pointed at the volume with the
// question. His commentaries on Aristotle and other works of natural
// philosophy by their titles, book, treatise and chapter ("Lib. XI Metaph.,
// tr. I, c. 13", "II de Anima, tr. 4, c. 12"); and on Scripture and
// Dionysius by chapter ("In Matth. 5, 3"). Pure functions;
// core/citation_relinking.ts links them.
import { sentencesBook, sentencesPlace } from './bonaventure_citations.ts';
import { workAt, type QuaracchiWork } from './quaracchi_works.ts';
import type { DivisionType } from './quaracchi_divisions.ts';
import type { CitationPart } from './summa_thml.ts';

// Albert ("B. Albert.", "St. Albert the Great", "Albertus Magnus", "S.
// Alberti M."), as the extraction names him; not Albert of Saxony, nor
// another Albert
export const ALBERT_AUTHOR = (
  /^(?:(?:b|bl|s|st|saint|blessed)\.?\s+)?albert(?:us|i|o)?\.?(?:\s+(?:magnus|magni|m\.|the\s+great|le\s+grand))?\.?$/i
);

// The Commentary on the Sentences, by its title: "III Sent.", "In
// Sententias", "Commentum super Sententias", "Sentences commentary"
const SENTENCES = /\bsent/i;

const ROMAN: Record<string, number> = { i: 1, v: 5, x: 10, l: 50 };

const numberOf = (numeral: string): number => (
  /^\d+$/.test(numeral)
    ? Number(numeral)
    : [...numeral.toLowerCase()].reduce((sum, l, i, all) => {
        const v = ROMAN[l]!;
        return sum + (v < (ROMAN[all[i + 1] ?? ''] ?? 0) ? -v : v);
      }, 0)
);

// A volume and page of Borgnet's edition: after "Borgnet" ("[ed. Borgnet]
// 28. 46b", "Borgnet edition: XXVII, 408", "ed. Borgnet, t. 26, p. 120"),
// or "B5.315a"
export const borgnetPlace = (text: string): { volume: number, page: number } | undefined => {
  // (its volume's numeral in capitals; or as "B9.125a", its ninth volume)
  const m = text.match(/[Bb]orgnet\]?.{0,30}?(?<![A-Za-z])([IVXL]{1,6}|\d{1,2})\s*[.,:]\s*(?:p\.\s*)?(\d{1,4})/)
    ?? text.match(/\bB(\d{1,2})\.(\d{1,4})[ab]?\b/);
  const volume = m === null ? 0 : numberOf(m[1]!);
  return m === null || volume < 1 || volume > 38 ? undefined : { volume, page: Number(m[2]) };
};

export type AlbertCitation = { author: string, title: string, location: string, raw: string };

// The work and places a citation of Albert cites, of these works (those
// held); undefined when it's not his, or names none of them. pagesOf: a
// work's pages' places; commented: the book and distinction of the page of
// a commentary on the Sentences the citation is on.
export const albertPlace = (
  c: AlbertCitation, works: QuaracchiWork[], pagesOf: (bookId: string) => { parts: CitationPart[] }[],
  commented?: CitationPart[],
): { bookId: string, places: CitationPart[][] } | undefined => {
  const his    = ALBERT_AUTHOR.test(c.author.trim());
  const quoted = his ? borgnetPlace(`${ c.location } ${ c.raw }`) : undefined;
  const atPage = quoted === undefined ? undefined : workAt(works, quoted.volume, quoted.page);
  const text   = c.location.trim().length > 0 ? c.location : c.raw.replace(/^.*?\bsent\w*\.?/i, '');
  // "hic": the distinction commented on, where the citation is
  const here   = /\bhic\b/i.test(`${ c.location } ${ c.raw }`) ? commented : undefined;
  const book   = !his ? undefined : sentencesBook(c.title, c.raw) ?? here?.[0]?.value;
  const named  = his && (SENTENCES.test(`${ c.title } ${ c.raw }`) || here !== undefined);
  const where  = here !== undefined && !/\bd(?:ist)?\.?\s*\d|\bd(?:ist)?\.?\s*[ivxl]+\b/i.test(text)
    ? `d. ${ here[1]!.value } ${ text.replace(/\bhic\b/i, '') }`
    : text;

  if (atPage !== undefined && quoted !== undefined) {
    return { bookId: atPage.id, places: [[{ type: 'page', value: quoted.page }]] };
  }
  else if (albertSummaPlace(c, works, pagesOf) !== undefined) {
    return albertSummaPlace(c, works, pagesOf);
  }
  else if (his && philosophyPlace(c, works, pagesOf) !== undefined) {
    return philosophyPlace(c, works, pagesOf);
  }
  else if (named && book !== undefined) {
    // the volume of the book whose pages have the place
    const found = works
      .filter((w) => w.places.kind === 'borgnet-sentences' && w.places.book === book)
      .map((w) => ({ id: w.id, places: sentencesPlace(book, where, pagesOf(w.id)) }))
      .filter((w) => w.places.some((parts) => parts.some((p) => p.type === 'distinction')))[0];
    return found === undefined ? undefined : { bookId: found.id, places: found.places };
  }
  else {
    return undefined;
  }
};

// The Summae, by their titles: "Summa theologiae", "S. th.", "Summa" (his
// theology); "Summa de creaturis", "De IV coaequaevis" (its first part), "De
// homine" (its second)
const THEOLOGIAE = /^(?:s(?:umma)?\.?\s*th(?:eol\w*)?\b|summ(?:a|ae|æ)\.?\s*theol|summa\b(?!.*\bcreat))/i;
const CREATURIS  = /creat|co(?:ae|æ)qu(?:ae|æ)?v|co(?:ae|æ)v|de\s+homine/i;

const ROMAN_PART = /^(?:i{1,2}|[12])$/i;

// A Summa citation's place: its part (a numeral before the question, "2a",
// "p. II"), question, member, article and particula, labelled; the treatise
// passed over
export const summaPlace = (text: string): { part?: number, parts: CitationPart[] } => {
  const tokens = [...text.replace(/\(.*$|\bad\s+\d.*$/i, '').matchAll(
    // ("2a": the second, its ending on its figure)
    /(?:([a-z]+)\.?\s*)?(\d+(?:a|ae|æ)?|\b[ivxlc]+\b)(?![a-z])/gi,
  )];
  const parts: CitationPart[] = [];
  let part: number | undefined;

  for (const t of tokens) {
    const label = (t[1] ?? '').toLowerCase();
    const value = numberOf(t[2]!.replace(/(?:a|ae|æ)$/i, ''));
    const asked = parts.some((p) => p.type === 'question');
    const type  = /^(?:q|qu|quaest\w*|quest\w*)$/.test(label) ? 'question'
      : /^(?:m|membr\w*)$/.test(label) ? 'member'
        : /^(?:a|art\w*)$/.test(label) ? 'article'
          : /^(?:part\w*|p)$/.test(label) && parts.some((p) => p.type === 'article') ? 'particula'
            : undefined;

    if (type !== undefined && !parts.some((p) => p.type === type)) {
      parts.push({ type, value });
    }
    else if (type === undefined && !asked && part === undefined && !/^(?:tr|tract\w*)$/.test(label)
      && ROMAN_PART.test(t[2]!.replace(/(?:a|ae|æ)$/i, ''))) {
      // the part, before the question: "II, tr. 1", "S. I.", "p. II", "2a"
      part = value;
    }
  }
  return { ...(part === undefined ? {} : { part }), parts };
};

// The work and place a citation of one of his Summae cites, of these works
// (the volumes held): the volume of the part with the question, the place as
// far as a page has it
export const albertSummaPlace = (
  c: AlbertCitation, works: QuaracchiWork[], pagesOf: (bookId: string) => { parts: CitationPart[] }[],
): { bookId: string, places: CitationPart[][] } | undefined => {
  const title     = c.title.trim();
  const creaturis = CREATURIS.test(title);
  const summa     = creaturis ? 'summa-de-creaturis' : THEOLOGIAE.test(title) ? 'summa-theologiae' : undefined;
  const read      = summaPlace(c.location.trim().length > 0 ? c.location : c.raw);
  const part      = /co(?:ae|æ)?qu|co(?:ae|æ)v/i.test(title) ? 1 : /homine/i.test(title) ? 2 : read.part;
  const place     = part === undefined ? [] : [{ type: 'part', value: part }, ...read.parts];
  const onPage    = (rows: { parts: CitationPart[] }[], n: number) => rows.some((row) => (
    place.slice(0, n).every((p, i) => row.parts[i]?.type === p.type && row.parts[i]?.value === p.value)
  ));

  if (!ALBERT_AUTHOR.test(c.author.trim()) || summa === undefined || part === undefined
    || !read.parts.some((p) => p.type === 'question')) {
    return undefined;
  }
  else {
    // the volume with the question; its place as far as a page has it
    const found = works.filter((w) => w.id.startsWith(`albert-${ summa }-`)).find((w) => onPage(pagesOf(w.id), 2));
    const rows  = found === undefined ? [] : pagesOf(found.id);
    let n       = place.length;
    while (n > 2 && !onPage(rows, n)) {
      n--;
    }
    return found === undefined ? undefined : { bookId: found.id, places: [place.slice(0, n)] };
  }
};

// His commentaries on Aristotle and other works of natural philosophy (see
// ALBERT_PHILOSOPHY in core/albert_works.ts), and on Scripture and
// Dionysius ("In Matth.", "In Luc. c. 1", "In De cael. hier. c. 7"), by
// their titles as cited
// ("Lib. XI Metaph.", "II. de Mineral.", "In II Phys.", "De Caelo et Mundo"),
// the more particular first ("De natura et origine animae" before "De
// anima", "De motibus animalium" before "De animalibus"): [the work's id
// (after "albert-"), without the volume of De animalibus, its title]
const PHILOSOPHY_TITLES: [string, RegExp][] = [
  // his commentaries on Scripture and on Dionysius (ALBERT_COMMENTARIES)
  ['in-de-caelesti-hierarchia', /c(?:ae|æ|oe|œ)?lest|c(?:ae|æ|oe|œ)l\.\s*hier/],
  ['in-de-ecclesiastica-hierarchia', /eccl\w*\.?\s*hier/],
  ['in-de-mystica-theologia', /myst\w*\.?\s*theol/],
  ['de-muliere-forti', /mulier\w*\s+fort/],
  ['in-matthaeum', /\bmatt?h/],
  ['in-marcum', /\bmarc|\bmark\b/],
  ['in-lucam', /\bluc|\bluke\b/],
  ['in-joannem', /\b(?:jo|io)ann|\bjohn\b/],
  ['in-danielem', /\bdaniel/],
  ['in-baruch', /\bbaruch/],
  ['in-threnos', /\bthren|lamentat/],
  ['in-osee', /\b(?:osee|hosea)\b/],
  ['in-joel', /\b(?:joel|ioel)\b/],
  ['in-amos', /\bamos\b/],
  ['in-abdiam', /\b(?:abd|obad)/],
  ['in-jonam', /\b(?:jon|ion)(?:a|am|ae|æ|as|ah)\b/],
  ['in-michaeam', /\b(?:mich(?:ae|æ)|micah)/],
  ['in-nahum', /\bnahum/],
  ['in-habacuc', /\bhaba[ck]/],
  ['in-sophoniam', /\b(?:soph|zeph)/],
  ['in-aggaeum', /\b(?:agg|hagg)/],
  ['in-zachariam', /\b(?:zach|zech)/],
  ['in-malachiam', /\bmalach/],
  ['de-natura-et-origine-animae', /origine\s+anim/],
  ['de-motibus-animalium', /motib\w*\s+animal/],
  ['de-motibus-progressivis', /progress/],
  ['de-causis-proprietatum-elementorum', /element/],
  ['de-causis-et-processu-universitatis', /processu|\bde\s+causis\b/],
  ['de-unitate-intellectus', /unitate\s+intellect/],
  ['de-intellectu-et-intelligibili', /intelligib/],
  ['de-natura-locorum', /locorum/],
  ['de-passionibus-aeris', /passion\w*\s+a[eë]r/],
  ['de-praedicabilibus', /pr(?:ae|æ|e)dicab|isagog|porphyr/],
  ['de-praedicamentis', /pr(?:ae|æ|e)dicament|categor/],
  ['de-sex-principiis', /sex\s+princip/],
  ['perihermenias', /peri\s*h?erm|interpretat/],
  ['priora-analytica', /\bprior/],
  ['posteriora-analytica', /\bposter/],
  ['topica', /\btopic/],
  ['elenchi', /elench/],
  ['metaphysica', /metaph/],
  ['physica', /\bphys/],
  ['de-caelo-et-mundo', /\bc(?:ae|æ|oe|œ|e)lo\b/],
  ['de-generatione-et-corruptione', /generat/],
  ['meteora', /meteor/],
  ['mineralia', /mineral/],
  ['ethica', /\bethic/],
  ['politica', /\bpolit/],
  ['de-sensu-et-sensato', /\bsensu\b/],
  ['de-memoria-et-reminiscentia', /memor/],
  ['de-somno-et-vigilia', /\bsomno/],
  ['de-spiritu-et-respiratione', /spiritu\b.*respir|respirat/],
  ['de-aetate', /(?:ae|æ)tate|juvent|iuvent|senect/],
  ['de-nutrimento-et-nutribili', /nutrim/],
  ['de-morte-et-vita', /\bmorte\b/],
  ['de-vegetabilibus', /vegeta|\bplant/],
  ['speculum-astronomiae', /speculum/],
  ['de-animalibus', /\banimal/],
  ['de-anima', /\banim(?:a|ae|æ)\b/],
];

// A place's numerals, each labelled or not: "Lib. XVI, Tract. I, cap. 6",
// "l. xvi, tr. ii, cc. i", "II, tr. 4, c. 12", "I, 1, 2"
const PHILOSOPHY_NUMERAL = /\b(?:(lib|liber|l|tract|tractatus|tr|t|capp|caput|cap|cc|chap|c)\.?\s*)?(\d+|[ivxl]+)\b/gi;

const LABELLED: [RegExp, DivisionType][] = [
  [/^(?:lib|liber|l)$/i, 'book'], [/^(?:tract|tractatus|tr|t)$/i, 'treatise'], [/^(?:capp|caput|cap|cc|chap|c)$/i, 'chapter'],
];

// A citation's place in a work divided by these levels: its book (a numeral
// in its title, "Lib. XI Metaph.", "II. de Mineral.", or in its place),
// treatise and chapter, as labelled ("tract.", "cap.") or, unlabelled, the
// next of them in order ("II, tr. 4", "I, 1, 2"), as far as they're read in
// order; not the edition's volume and page after ("ed. cit., VI, 604")
export const philosophyParts = (levels: DivisionType[], title: string, location: string): CitationPart[] => {
  const place   = location.replace(/\(.*$|\b(?:ed|edit|vol|tom|opp?)\.?\s.*$|\bborgnet.*$|\bB\d+\..*$/i, '');
  // (before the work's name: "In II Phys.", "Comment. super II. de Anima")
  const inTitle = title.match(/\b(\d+|[ivxl]+)\.?\s+(?=de\b|[a-z]{3,})/i);
  const read    = new Map<string, number>(
    inTitle === null || !levels.includes('book') ? [] : [['book', numberOf(inTitle[1]!)]],
  );
  let last      = read.size > 0 ? 0 : -1;

  for (const m of place.matchAll(PHILOSOPHY_NUMERAL)) {
    const labelled = m[1] === undefined ? undefined : LABELLED.find(([p]) => p.test(m[1]!))?.[1];
    const level    = labelled !== undefined ? levels.indexOf(labelled) : last + 1;
    if (level > last && level < levels.length && !read.has(levels[level]!)) {
      read.set(levels[level]!, numberOf(m[2]!));
      last = level;
    }
  }
  const upTo = levels.findIndex((type) => !read.has(type));
  return levels.slice(0, upTo < 0 ? levels.length : upTo).map((type) => ({ type, value: read.get(type)! }));
};

// The work and place a citation of one of these works cites, of these works
// (those held): the volume with the book (of De animalibus), the place as
// far as a page has it; undefined when its title names none of them, or its
// place begins with none of the divisions the work is cited by
export const philosophyPlace = (
  c: AlbertCitation, works: QuaracchiWork[], pagesOf: (bookId: string) => { parts: CitationPart[] }[],
): { bookId: string, places: CitationPart[][] } | undefined => {
  const title      = c.title.trim().length > 0 ? c.title : c.raw;
  const named      = PHILOSOPHY_TITLES.find(([, pattern]) => pattern.test(title.toLowerCase()))?.[0];
  const candidates = works.filter((w) => w.id === `albert-${ named }` || w.id.startsWith(`albert-${ named }-`));
  const levels     = candidates[0]?.places.kind === 'divisions' ? candidates[0].places.levels : [];
  const place      = philosophyParts(levels, title, c.location.trim().length > 0 ? c.location : c.raw);
  const onPage     = (rows: { parts: CitationPart[] }[], n: number) => rows.some((row) => (
    place.slice(0, n).every((p, i) => row.parts[i]?.type === p.type && row.parts[i]?.value === p.value)
  ));
  const found      = place.length === 0 ? undefined : candidates.find((w) => onPage(pagesOf(w.id), 1));
  let n            = place.length;
  while (found !== undefined && n > 1 && !onPage(pagesOf(found.id), n)) {
    n--;
  }
  return named === undefined || found === undefined ? undefined : { bookId: found.id, places: [place.slice(0, n)] };
};
