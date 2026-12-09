// Linking the citations that cite a book in the collection but aren't pointed
// at it: those made before the book was imported (a book's citations are
// linked when it is crawled, against the books there then), and those whose
// author the extraction left out. Each unlinked citation, in reading order:
//
// 1. gets the author its title says, when it has none (fillCitationAuthors);
// 2. if it cites the Summa, or a work cited by its Latin aliases (the
//    Fathers', Aristotle's, Boethius's, the Contra Gentiles, Dionysius's,
//    Hugh's De Sacramentis, Anselm's treatises: see core/fathers_citations.ts),
//    is pointed at it with its places read again, as
//    summa_update_incoming_citations.ts and
//    fathers_update_incoming_citations.ts do (a Summa citation's from its
//    location when its raw text gives none); one whose places can't be read,
//    or are on no page of the work, is left unlinked;
// 3. if it cites Aquinas's commentary on the Sentences, is pointed at it
//    with its places read (book, distinction, question, article: see
//    core/aquinas_sentences_citations.ts), whether a page of the
//    translation held has them or not (it has only some of the work); those
//    pointed at it by title before have their places read too;
// 4. if it cites the Bible, is pointed at the Bible the collection holds
//    (the Douay-Rheims, by its alternate id) with its places read as Douay
//    places, as core/extracted_bible_citations.ts reads them; one whose
//    places are on no page of it is pointed at it all the same when its
//    title names the Bible or a book of it;
// 5. if it cites St. Bonaventure in the Quaracchi edition, by its volume and
//    page or a place in the Commentary on the Sentences, is pointed at the
//    work there (see core/bonaventure_citations.ts); and St. Albert's, in
//    Borgnet's, likewise (see core/albert_citations.ts), and St. Robert
//    Bellarmine's, in the Naples edition (see core/bellarmine_citations.ts),
//    Scotus's, in the Vivès (see core/scotus_citations.ts), and Suárez's,
//    in the Vivès (see core/suarez_citations.ts);
//    John of St. Thomas's, by part, question, disputation, article and
//    paragraph, or Vivès's tome and page (see core/poinsot_citations.ts),
//    the Salmanticenses' Cursus Theologicus, by treatise, disputation,
//    dubium and paragraph, or Palmé's tome and page (see
//    core/salmanticenses_citations.ts),
//    and St. Alphonsus's, by book and paragraph number (see
//    core/liguori_citations.ts: his work, without a place, when none is read);
// 5a. if it cites the Patrologia Latina by volume and column, is pointed at
//    the work there, held as a book of the collection (see
//    core/patrologia_citations.ts), before all but those above;
// 5b. if it cites Gratian's Decretum, is pointed at it, held in the Patrologia
//    Latina, at its distinction, or cause and question, and canon (see
//    core/decretum_citations.ts);
// 6. if it cites the Sentences (Peter Lombard, "the Master": see
//    core/scholastic_epithets.ts), has its place read again, in a
//    commentary on them from the distinction it comments on where the place
//    is left out (see core/lombard_citations.ts), and is pointed at them,
//    held in the Patrologia Latina (PL 192), at that place when it's on a
//    page of them; else (not held) matched as the others are, below, the
//    place kept for when they are;
// 7. else (and then) is matched by author and title (matchCitedBooks), keeping its
//    locations.
//
// A citation is never pointed at its own book. Pure functions;
// lib/citation_relinking.ts reads the citations and saves the plan.
import type { PlaceGroup } from './citation_groups.ts';
import { fillCitationAuthors } from './citation_authors.ts';
import { matchCitedBooks } from './cited_books.ts';
import { ARISTOTLE_WORKS } from './aristotle_citations.ts';
import { DIONYSIUS_WORKS } from './dionysius_citations.ts';
import {
  citedFatherWork, divisionTypes, FATHER_WORKS, labelledPlaces, locationText, parseFatherLocation, placeOnPage,
  scholasticLocation,
  type FatherWork,
} from './fathers_citations.ts';
import {
  ANSELM_ALIAS_WORKS, AQUINAS_DISPUTED_WORKS, BOETHIUS_WORKS, CONTRA_GENTILES_WORKS, HUGH_WORKS,
} from './medieval_citations.ts';
import { isIbid, isSummaCitation, lastPlace, parseSummaCitation, type SummaPlace } from './summa_citations.ts';
import { SUMMA_BOOK_ID, type CitationPart } from './summa_thml.ts';
import { bonaventurePlace } from './bonaventure_citations.ts';
import { albertPlace } from './albert_citations.ts';
import { ALBERT_WORKS } from './albert_works.ts';
import { scotusPlace } from './scotus_citations.ts';
import { SCOTUS_WORKS } from './scotus_works.ts';
import { suarezPlace, suarezWorkNamed } from './suarez_citations.ts';
import { SUAREZ_WORKS } from './suarez_works.ts';
import { bellarminePlace, bellarmineWorkNamed } from './bellarmine_citations.ts';
import { BELLARMINE_WORKS } from './bellarmine_works.ts';
import { decretumPlaces } from './decretum_citations.ts';
import { liguoriPlaces, liguoriWork } from './liguori_citations.ts';
import { poinsotPlaces, poinsotWork } from './poinsot_citations.ts';
import { salmanticensesPlaces, salmanticensesWork } from './salmanticenses_citations.ts';
import { patrologiaPlace, type CollectedWork } from './patrologia_citations.ts';
import {
  AQUINAS_SENTENCES_ID, aquinasSentencesPlaces, isAquinasSentencesCitation,
} from './aquinas_sentences_citations.ts';
import { QUARACCHI_WORKS } from './quaracchi_works.ts';
import { BIBLE_BOOK_ID } from './bible.ts';
import { DOUAY_BOOK_ID } from './douay_thml.ts';
import { extractedBiblePlaces, isBibleCitation, namesBible } from './extracted_bible_citations.ts';
import {
  commentedPlace, isSentencesCitation, SENTENCES_COMMENTARIES, sentencesCitationPlace,
} from './lombard_citations.ts';

// The works cited by aliases, tried in this order
export const ALIAS_WORKS: FatherWork[] = [
  ...FATHER_WORKS, ...ARISTOTLE_WORKS, ...BOETHIUS_WORKS, ...CONTRA_GENTILES_WORKS, ...DIONYSIUS_WORKS,
  ...HUGH_WORKS, ...ANSELM_ALIAS_WORKS, ...AQUINAS_DISPUTED_WORKS,
];

export type RelinkCitation = {
  id: string,
  source_book_id: string,
  author: string,
  title: string,
  location: string,
  raw: string,
  reference_book_id: string | null,
  // the page of the source book its footnote is on
  source_footnote_page?: number,
  // the collection it cites the work in, and its volume (see
  // core/patrologia_citations.ts)
  collection?: string | null,
  issue?: string | null,
};

export type Book = { id: string, title: string, author: string };

// A work's pages, by the parts they're cited by (book_pages_to_citations)
export type WorkPages = Map<string, { pageId: number, parts: CitationPart[] }[]>;

export type RelinkPlan = {
  // authors filled in (and placeholder titles blanked), to save
  names: { id: string, author: string, title: string }[],
  // citations pointed at the Summa or an alias work, with their places
  located: { bookId: string, citations: { id: string, groups: PlaceGroup[] }[] }[],
  // citations pointed at a book matched by author and title
  links: { citationId: string, bookId: string }[],
  // citations left unlinked whose places are read again (of the Sentences,
  // none held), with them
  regrouped: { id: string, groups: PlaceGroup[] }[],
  // citations of the Summa or an alias work whose places couldn't be read, or
  // are on no page of it: left unlinked
  unplaced: number,
};

// The citations with their authors filled in (see fillCitationAuthors), each
// book's together: whether a book cites Aquinas by name decides some
const withAuthors = (citations: RelinkCitation[]): RelinkCitation[] => {
  const byBook = new Map<string, RelinkCitation[]>();
  for (const c of citations) {
    byBook.set(c.source_book_id, [...(byBook.get(c.source_book_id) ?? []), c]);
  }

  const filled = new Map([...byBook.values()].flatMap((cs) => fillCitationAuthors(cs).map((c) => [c.id, c])));
  return citations.map((c) => filled.get(c.id) ?? c);
};

// The places an alias work's citation cites on its pages, as
// fathers_update_incoming_citations.ts reads them; none when they can't be
// read or are on none of its pages
const aliasPlaces = (c: RelinkCitation, work: FatherWork, pages: WorkPages): PlaceGroup[] => {
  const rows   = pages.get(work.bookId) ?? [];
  const prefix = work.prefix ?? [];
  const types  = (work.types ?? divisionTypes(rows)).slice(prefix.length);
  const raw    = c.location || c.raw;

  const read = work.labelled === true
    ? labelledPlaces(c.location, c.raw, types)
    : parseFatherLocation(scholasticLocation(locationText(c, work.title), c.raw), types);
  return read
    .map((parts) => placeOnPage([...prefix, ...parts], rows))
    .flatMap((parts) => (parts === undefined ? [] : [{ raw, parts }]));
};

// Whether a place read as the Summa's (book, question, ...) is a question of
// it: on its pages when they're given (a misread "Ib. I 267" isn't: the First
// Part has 119 questions). Its other parts are kept as written.
const isSummaQuestion = (place: CitationPart[], pages: WorkPages): boolean => {
  const rows = pages.get(SUMMA_BOOK_ID) ?? [];
  return rows.length === 0 || rows.some((r) => (
    r.parts[0]?.value === place[0]?.value && r.parts[1]?.value === place[1]?.value
  ));
};

// What to link of the citations (every citation, linked or not, in reading
// order: by source book, footnote page, then id, as an "Ibid." needs), to
// these books. pages: the pages of the Summa and the alias works among the
// books, those imported with their divisions (and the Douay-Rheims's, and
// the collections' works'). bibleGroups: the places the unlinked citations
// of the Bible were saved with, by citation id. collected: the books in
// collections (see model/collections.ts).
// Whether a page's place is the place cited
const samePlace = (parts: CitationPart[], place: CitationPart[]): boolean => (
  parts.length === place.length && parts.every((p, i) => p.type === place[i]!.type && p.value === place[i]!.value)
);

// Lombard's Sentences and Gratian's Decretum, held in the Patrologia Latina
export const LOMBARD_SENTENCES_ID = 'pl-192-519-sententiarum-libri-quatuor';
export const GRATIAN_DECRETUM_ID = 'pl-187-29-decretum-gratiani-emendatum-et-notationibus-illustratum';

// A citation of Gratian's Decretum: by Gratian, or by its title alone (its
// author left out, or given as the Corpus Juris Canonici); not the
// Decretals, nor "Decret." (either)
const isGratianDecretum = (c: { author: string, title: string }): boolean => (
  (/^gratian(?:us|i)?\.?$/i.test(c.author.trim()) && /\bdecret(?!al)/i.test(c.title))
  || (/^(?:|corpus\s+juris\s+canonici)$/i.test(c.author.trim()) && /^decretum(?:\s+gratiani)?\.?$/i.test(c.title.trim()))
);

// Whether a page's place row is among a group's parts, as model/cited_pages.ts
// matches them: its first part the group's first, each of its parts one of
// the group's
const rowInGroup = (parts: CitationPart[], group: CitationPart[]): boolean => (
  parts.length > 0 && parts[0]!.type === group[0]?.type && parts[0]!.value === group[0]?.value
  && parts.every((p) => group.some((g) => g.type === p.type && g.value === p.value))
);

export const relinkPlan = (
  citations: RelinkCitation[], books: Book[], pages: WorkPages,
  bibleGroups: Map<string, CitationPart[][]> = new Map(), collected: CollectedWork[] = [],
): RelinkPlan => {
  const filled             = withAuthors(citations);
  const linking            = new Set(books.map((b) => b.id));
  const summa              = linking.has(SUMMA_BOOK_ID);
  const aliases            = ALIAS_WORKS.filter((w) => linking.has(w.bookId) && (pages.get(w.bookId) ?? []).length > 0);
  const works              = QUARACCHI_WORKS.filter((w) => linking.has(w.id));
  const albertWorks        = ALBERT_WORKS.filter((w) => linking.has(w.id));
  const bellarmineWorks    = BELLARMINE_WORKS.filter((w) => linking.has(w.id));
  const scotusWorks        = SCOTUS_WORKS.filter((w) => linking.has(w.id));
  const suarezWorks        = SUAREZ_WORKS.filter((w) => linking.has(w.id));
  const liguoriHeld        = new Set([...linking].filter((id) => id.startsWith('liguori-')));
  const poinsotHeld        = new Set([...linking].filter((id) => id.startsWith('poinsot-')));
  const salmanticensesHeld = new Set([...linking].filter((id) => id.startsWith('salmanticenses-')));
  const bible              = linking.has(DOUAY_BOOK_ID) ? pages.get(DOUAY_BOOK_ID) ?? [] : undefined;
  const aquinasSentences   = linking.has(AQUINAS_SENTENCES_ID);
  const lombard            = linking.has(LOMBARD_SENTENCES_ID);
  const gratian            = linking.has(GRATIAN_DECRETUM_ID);
  // the commentaries on the Sentences, whose pages say what they comment on
  const commentaries = new Set([
    ...SENTENCES_COMMENTARIES, ...QUARACCHI_WORKS.filter((w) => w.places.kind === 'sentences').map((w) => w.id),
    ...ALBERT_WORKS.filter((w) => w.places.kind === 'borgnet-sentences').map((w) => w.id),
    ...SCOTUS_WORKS.filter((w) => w.places.kind === 'scotus-sentences').map((w) => w.id),
  ]);
  // the book and distinction a citation's footnote is on, in a commentary
  const commentedOn = (c: RelinkCitation) => (
    commentaries.has(c.source_book_id) && c.source_footnote_page !== undefined
      ? commentedPlace(pages.get(c.source_book_id) ?? [], c.source_footnote_page)
      : undefined
  );
  const sentences   = (c: RelinkCitation) => sentencesCitationPlace(c, commentedOn(c));

  // a citation of St. Bonaventure's works in the Quaracchi edition, by its
  // volume and page or place (see core/bonaventure_citations.ts)
  const bonaventure = (c: RelinkCitation) => {
    const found = works.length === 0 ? undefined : bonaventurePlace(c, works, (id) => pages.get(id) ?? []);
    return found?.bookId === c.source_book_id ? undefined : found;
  };

  // a citation of St. Albert's works in Borgnet's edition (see
  // core/albert_citations.ts)
  const albert = (c: RelinkCitation) => {
    const found = albertWorks.length === 0
      ? undefined
      : albertPlace(c, albertWorks, (id) => pages.get(id) ?? [], commentedOn(c));
    return found?.bookId === c.source_book_id ? undefined : found;
  };

  // a citation of St. Robert Bellarmine's works in the Naples edition (see
  // core/bellarmine_citations.ts)
  const bellarmine = (c: RelinkCitation) => {
    const found = bellarmineWorks.length === 0
      ? undefined
      : bellarminePlace(c, bellarmineWorks, (id) => pages.get(id) ?? []);
    return found?.bookId === c.source_book_id ? undefined : found;
  };

  // a citation of Scotus's works in the Vivès edition (see
  // core/scotus_citations.ts)
  const scotus = (c: RelinkCitation) => {
    const found = scotusWorks.length === 0 ? undefined : scotusPlace(c, scotusWorks, (id) => pages.get(id) ?? []);
    return found?.bookId === c.source_book_id ? undefined : found;
  };

  // a citation of Suárez's works in the Vivès edition (see
  // core/suarez_citations.ts)
  const suarez = (c: RelinkCitation) => {
    const found = suarezWorks.length === 0 ? undefined : suarezPlace(c, suarezWorks, (id) => pages.get(id) ?? []);
    return found?.bookId === c.source_book_id ? undefined : found;
  };
  const suarezNamed = (c: RelinkCitation) => {
    const named = suarezWorkNamed(c, suarezWorks);
    return named === c.source_book_id ? undefined : named;
  };

  // a citation of the Patrologia Latina by volume and column (see
  // core/patrologia_citations.ts)
  const collectedWorks = collected.filter((w) => linking.has(w.id));
  const patrologia     = (c: RelinkCitation) => {
    const found = collectedWorks.length === 0
      ? undefined
      : patrologiaPlace(c, collectedWorks, (id) => pages.get(id) ?? []);
    return found?.bookId === c.source_book_id ? undefined : found;
  };

  // a citation of St. Alphonsus's works (see core/liguori_citations.ts)
  const liguori = (c: RelinkCitation) => {
    const found = liguoriHeld.size === 0 ? undefined : liguoriWork(c, liguoriHeld);
    return found === c.source_book_id ? undefined : found;
  };

  // a citation of John of St. Thomas's works (see core/poinsot_citations.ts)
  const poinsot = (c: RelinkCitation) => {
    const found = poinsotHeld.size === 0 ? undefined : poinsotWork(c, poinsotHeld);
    return found === c.source_book_id ? undefined : found;
  };

  // a citation of the Salmanticenses' Cursus Theologicus (see
  // core/salmanticenses_citations.ts)
  const salmanticenses = (c: RelinkCitation) => {
    const found = salmanticensesHeld.size === 0 ? undefined : salmanticensesWork(c, salmanticensesHeld);
    return found === c.source_book_id ? undefined : found;
  };

  const located                   = new Map<string, { id: string, groups: PlaceGroup[] }[]>();
  const byTitle: RelinkCitation[] = [];
  // citations linked with no place read (the Bible's, the Sentences
  // commentary's)
  const unread: RelinkPlan['links']        = [];
  const regrouped: RelinkPlan['regrouped'] = [];
  let unplaced                             = 0;
  // the last place in the Summa cited in each book, for "Ibid." to refer back to
  let previous: { bookId: string, place: SummaPlace | undefined } | undefined;

  for (const c of filled) {
    const isSumma = summa && c.source_book_id !== SUMMA_BOOK_ID && isSummaCitation(c.title, c.author);
    const work    = isSumma ? undefined : citedFatherWork(c.author, c.title, c.location, aliases);

    if (isSumma) {
      const before  = previous?.bookId === c.source_book_id ? previous.place : undefined;
      const fromRaw = parseSummaCitation(c.raw, isIbid(c.raw) ? before : undefined);
      // the place may be only in the location, the raw text a quotation
      const groups = (fromRaw.length > 0 || c.location.trim().length === 0
        ? fromRaw
        : parseSummaCitation(c.location)).filter((g) => isSummaQuestion(g, pages));

      if (groups.length > 0) {
        previous = { bookId: c.source_book_id, place: lastPlace(groups) };
      }
      if (c.reference_book_id !== null) {
        // linked already
      }
      else if (groups.length > 0) {
        const raw = c.location || c.raw;
        located.set(SUMMA_BOOK_ID, [
          ...(located.get(SUMMA_BOOK_ID) ?? []),
          { id: c.id, groups: groups.map((parts) => ({ raw, parts })) },
        ]);
      }
      else {
        unplaced++;
      }
    }
    else if (aquinasSentences && isAquinasSentencesCitation(c) && c.source_book_id !== AQUINAS_SENTENCES_ID
      && (c.reference_book_id === null || c.reference_book_id === AQUINAS_SENTENCES_ID)) {
      // those linked to it by title before get their places read too
      const raw    = c.location || c.raw;
      const places = aquinasSentencesPlaces(c);

      if (places.length > 0) {
        located.set(AQUINAS_SENTENCES_ID, [
          ...(located.get(AQUINAS_SENTENCES_ID) ?? []),
          { id: c.id, groups: places.map((parts) => ({ raw, parts })) },
        ]);
      }
      else if (c.reference_book_id === null) {
        // the commentary, though no place in it read
        unread.push({ citationId: c.id, bookId: AQUINAS_SENTENCES_ID });
      }
    }
    else if (c.reference_book_id !== null && c.reference_book_id.startsWith('suarez-') && suarez(c) !== undefined) {
      // linked to one of Suárez's works by title before ("Disputationes
      // metaphysicae", its first volume's): pointed at the volume with
      // its place, its place read
      const { bookId, places } = suarez(c)!;
      const raw                = c.location || c.raw;
      located.set(bookId, [
        ...(located.get(bookId) ?? []), { id: c.id, groups: places.map((parts) => ({ raw, parts })) },
      ]);
    }
    else if (c.reference_book_id !== null) {
      // linked already
    }
    else if (patrologia(c) !== undefined) {
      const { bookId, places } = patrologia(c)!;
      const raw                = c.location || c.raw;
      located.set(bookId, [
        ...(located.get(bookId) ?? []), { id: c.id, groups: places.map((parts) => ({ raw, parts })) },
      ]);
    }
    else if (bible !== undefined && isBibleCitation(c.author) && c.source_book_id !== DOUAY_BOOK_ID) {
      const groups = extractedBiblePlaces({ ...c, groups: bibleGroups.get(c.id) ?? [] }, bible);

      if (groups.length > 0) {
        located.set(BIBLE_BOOK_ID, [...(located.get(BIBLE_BOOK_ID) ?? []), { id: c.id, groups }]);
      }
      else if (namesBible(c.title)) {
        // the Bible, though not a place in it: its places as saved
        unread.push({ citationId: c.id, bookId: BIBLE_BOOK_ID });
      }
      else {
        // another work the extraction named as the Bible's
        byTitle.push(c);
      }
    }
    else if (bonaventure(c) !== undefined) {
      const { bookId, places } = bonaventure(c)!;
      const raw                = c.location || c.raw;
      located.set(bookId, [
        ...(located.get(bookId) ?? []), { id: c.id, groups: places.map((parts) => ({ raw, parts })) },
      ]);
    }
    else if (albert(c) !== undefined) {
      const { bookId, places } = albert(c)!;
      const raw                = c.location || c.raw;
      located.set(bookId, [
        ...(located.get(bookId) ?? []), { id: c.id, groups: places.map((parts) => ({ raw, parts })) },
      ]);
    }
    else if (scotus(c) !== undefined) {
      const { bookId, places } = scotus(c)!;
      const raw                = c.location || c.raw;
      located.set(bookId, [
        ...(located.get(bookId) ?? []), { id: c.id, groups: places.map((parts) => ({ raw, parts })) },
      ]);
    }
    else if (suarez(c) !== undefined) {
      const { bookId, places } = suarez(c)!;
      const raw                = c.location || c.raw;
      located.set(bookId, [
        ...(located.get(bookId) ?? []), { id: c.id, groups: places.map((parts) => ({ raw, parts })) },
      ]);
    }
    else if (suarezNamed(c) !== undefined) {
      // Suárez's work, though no place in it read (its first volume)
      unread.push({ citationId: c.id, bookId: suarezNamed(c)! });
    }
    else if (bellarmine(c) !== undefined) {
      const { bookId, places } = bellarmine(c)!;
      const raw                = c.location || c.raw;
      located.set(bookId, [
        ...(located.get(bookId) ?? []), { id: c.id, groups: places.map((parts) => ({ raw, parts })) },
      ]);
    }
    else if (bellarmineWorkNamed(c, bellarmineWorks) !== undefined
      && bellarmineWorkNamed(c, bellarmineWorks) !== c.source_book_id) {
      // Bellarmine's work, though no place in it read
      unread.push({ citationId: c.id, bookId: bellarmineWorkNamed(c, bellarmineWorks)! });
    }
    else if (poinsot(c) !== undefined) {
      const bookId  = poinsot(c)!;
      const raw     = c.location || c.raw;
      const onPages = poinsotPlaces(c, bookId)
        .filter((place) => (pages.get(bookId) ?? []).some((p) => rowInGroup(p.parts, place)));
      // a place in more than one part (its part not said, see poinsotPlaces)
      // is none
      const inParts = new Set(onPages.filter((g) => g[0]?.type === 'part').map((g) => g[0]!.value));
      const groups  = onPages
        .filter((g) => inParts.size <= 1 || g[0]?.type !== 'part')
        .map((parts) => ({ raw, parts }));

      if (groups.length > 0) {
        located.set(bookId, [...(located.get(bookId) ?? []), { id: c.id, groups }]);
      }
      else {
        // his work, though no place on a page of it read
        unread.push({ citationId: c.id, bookId });
      }
    }
    else if (salmanticenses(c) !== undefined) {
      const bookId = salmanticenses(c)!;
      const raw    = c.location || c.raw;
      const groups = salmanticensesPlaces(c)
        .filter((place) => (pages.get(bookId) ?? []).some((p) => rowInGroup(p.parts, place)))
        .map((parts) => ({ raw, parts }));

      if (groups.length > 0) {
        located.set(bookId, [...(located.get(bookId) ?? []), { id: c.id, groups }]);
      }
      else {
        // their work, though no place on a page of it read
        unread.push({ citationId: c.id, bookId });
      }
    }
    else if (liguori(c) !== undefined) {
      const bookId = liguori(c)!;
      const raw    = c.location || c.raw;
      const groups = liguoriPlaces(c, bookId)
        .filter((place) => (pages.get(bookId) ?? []).some((p) => samePlace(p.parts, place)))
        .map((parts) => ({ raw, parts }));

      if (groups.length > 0) {
        located.set(bookId, [...(located.get(bookId) ?? []), { id: c.id, groups }]);
      }
      else {
        // his work, though no place on a page of it read
        unread.push({ citationId: c.id, bookId });
      }
    }
    else if (work !== undefined && work.bookId !== c.source_book_id) {
      const groups = aliasPlaces(c, work, pages);

      if (groups.length > 0) {
        located.set(work.bookId, [...(located.get(work.bookId) ?? []), { id: c.id, groups }]);
      }
      else {
        unplaced++;
      }
    }
    else if (lombard && isSentencesCitation(c) && c.source_book_id !== LOMBARD_SENTENCES_ID) {
      // the Sentences held (in the Patrologia Latina), at the distinction
      // cited when it's on a page of them, else the work
      const raw    = c.location || c.raw;
      const place  = sentences(c);
      const groups = place.length > 0 && (pages.get(LOMBARD_SENTENCES_ID) ?? []).some((p) => rowInGroup(p.parts, place))
        ? [{ raw, parts: place }]
        : [];
      if (groups.length > 0) {
        located.set(LOMBARD_SENTENCES_ID, [...(located.get(LOMBARD_SENTENCES_ID) ?? []), { id: c.id, groups }]);
      }
      else {
        unread.push({ citationId: c.id, bookId: LOMBARD_SENTENCES_ID });
      }
    }
    else if (isSentencesCitation(c) && sentences(c).length > 0) {
      regrouped.push({ id: c.id, groups: [{ raw: c.location || c.raw, parts: sentences(c) }] });
      byTitle.push(c);
    }
    else if (gratian && isGratianDecretum(c) && c.source_book_id !== GRATIAN_DECRETUM_ID) {
      // Gratian's Decretum held (in the Patrologia Latina), at the
      // distinction, or cause and question, cited when it's on a page of it
      // (see core/decretum_citations.ts), else the work
      const raw    = c.location || c.raw;
      const groups = decretumPlaces(c)
        .filter((place) => (pages.get(GRATIAN_DECRETUM_ID) ?? []).some((p) => rowInGroup(p.parts, place)))
        .map((parts) => ({ raw, parts }));
      if (groups.length > 0) {
        located.set(GRATIAN_DECRETUM_ID, [...(located.get(GRATIAN_DECRETUM_ID) ?? []), { id: c.id, groups }]);
      }
      else {
        unread.push({ citationId: c.id, bookId: GRATIAN_DECRETUM_ID });
      }
    }
    else {
      byTitle.push(c);
    }
  }

  const sources = new Map(byTitle.map((c) => [c.id, c.source_book_id]));
  const links   = matchCitedBooks(byTitle, books, []).referencing
    .filter((l) => sources.get(l.citationId) !== l.bookId);
  const before  = new Map(citations.map((c) => [c.id, c]));

  return {
    names: filled
      .filter((c) => c.reference_book_id === null)
      .filter((c) => before.get(c.id)!.author !== c.author || before.get(c.id)!.title !== c.title)
      .map(({ id, author, title }) => ({ id, author, title })),
    located: [...located].map(([bookId, cs]) => ({ bookId, citations: cs })),
    links:   [...unread, ...links],
    regrouped,
    unplaced,
  };
};
