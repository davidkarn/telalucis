import { sql } from 'kysely';
import { likePattern, type DbSelectQuery } from './model_utils.js';
import { AlternateIdsSql } from './alternate_ids.js';

export const CITATION_PARTS = 8;
export const CITATION_RANGE = Array.from({ length: CITATION_PARTS }, (_, i) => i + 1);

const groupPartPairs = (grp: string) => sql.join(CITATION_RANGE.map((n) => (
  sql`(${ sql.ref(`${ grp }.part${ n }_type`) }, ${ sql.ref(`${ grp }.part${ n }_value`) })`
)));

const groupHasRowParts = (row: string, grp: string) => sql.join(
  CITATION_RANGE.map((n) => {
    const type  = sql.ref(`${ row }.citation_part_${ n }_type`);
    const value = sql.ref(`${ row }.citation_part_${ n }_value`);
    return sql`(${ type } is null or (${ type }, ${ value }) in (${ groupPartPairs(grp) }))`;
  }),
  sql` and `,
);

const citesPrintedPage = (printed: number, cit = 'citations') => sql<boolean>`exists (
  select 1 from citation_groups grp
  where grp.citation_id = ${ sql.ref(`${ cit }.id`) }
    and ('page', ${ printed }::integer) in (${ groupPartPairs('grp') }))`;

// The ids of the citations of a page by its citation parts: a citation_groups row having each part
// of one of the page's book_pages_to_citations rows (its first part first). Found one of two ways:
// The groups of the page's rows are found through citation_groups_parts_covering_idx, read in
// order from the index alone, even when many (a first part many works share).
// - fromBookCitations: for a book cited little, they're kept to the book's own citations
//   (pointing at it or one of its alternate ids), their ids read in order from
//   citations_reference_book_id_id_idx, the two joined. Not each group's citation read from the
//   table to be left out ("book 1": all of Genesis, and every work's first book; tens of
//   thousands), nor each of the book's citations' groups looked up (the Sentences commentary's
//   4,605: thousands of scattered pages). See migrations/0065_citations_reference_book_id_
//   covering_index.ts
// - else the groups' citations are read from the table, then kept if the book's: the Bible's
//   521,000 citation ids are too many to read
const citingIdsByParts = (bookId: string, pageNumber: number, fromBookCitations: boolean) => (
  fromBookCitations
    // offset 0 keeps the planner from looking each group's citation up after all
    ? sql<string>`(
      select grp.citation_id
      from book_pages_to_citations bpc
      join citation_groups grp
        on grp.part1_type = bpc.citation_part_1_type
        and grp.part1_value = bpc.citation_part_1_value
      join (
        select citations.id from citations
        where citations.reference_book_id in ${ AlternateIdsSql.idsCitedAs(bookId) }
        offset 0
      ) cited on cited.id = grp.citation_id
      where bpc.book_id = ${ bookId } and bpc.page_number = ${ pageNumber }
        and ${ groupHasRowParts('bpc', 'grp') })`
    : sql<string>`(
      select grp.citation_id
      from book_pages_to_citations bpc
      join citation_groups grp
        on grp.part1_type = bpc.citation_part_1_type
        and grp.part1_value = bpc.citation_part_1_value
      where bpc.book_id = ${ bookId } and bpc.page_number = ${ pageNumber }
        and ${ groupHasRowParts('bpc', 'grp') })`
);

// Citations of the book's page: by its printed number, or by its parts (see citingIdsByParts)
const citesPage = <O>(
  bookId: string, printedNumber: string|null, pageNumber: number, fromBookCitations = false,
) => (
  (query: DbSelectQuery<'citations', O>) => query.where((eb) => (
    eb.or([
      ...(printedNumber === null ? [] : [citesPrintedPage(printedNumber)]),
      eb('citations.id', 'in', citingIdsByParts(bookId, pageNumber, fromBookCitations)),
    ])
  ))
);

const citesBook = <O>(bookId: string) => (query: DbSelectQuery<'citations', O>) => (
  query.where((eb) => eb.and([
    eb('citations.reference_book_id', 'in', AlternateIdsSql.idsCitedAs(bookId)),
  ]))
);


// Citations whose title, author, collection, issue or raw text contains the search, ignoring case;
// all of them for an empty search
const matchingSearch = <O>(search: string) => (query: DbSelectQuery<'citations', O>) => {
  if (search.trim().length > 0) {
    const pattern = likePattern(search.trim());

    return query.where((eb) => eb.or([
      eb('citations.title', 'ilike', pattern),
      eb('citations.author', 'ilike', pattern),
      eb('citations.collection', 'ilike', pattern),
      eb('citations.issue', 'ilike', pattern),
      eb('citations.raw', 'ilike', pattern),
    ]));
  }
  else {
    return query;
  }
};

// Whether a citation points at the book it cites (its reference_book_id is set)
export const CITATION_MATCHES = ['all', 'matched', 'unmatched'] as const;
export type CitationMatch = typeof CITATION_MATCHES[number];

// The citations in a book's footnotes; all citations without a book
const inBook = <O>(bookId: string | undefined) => (query: DbSelectQuery<'citations', O>) => (
  bookId === undefined ? query : query.where('citations.source_book_id', '=', bookId)
);

const withMatch = <O>(match: CitationMatch) => (query: DbSelectQuery<'citations', O>) => {
  if (match === 'matched') {
    return query.where('citations.reference_book_id', 'is not', null);
  }
  else if (match === 'unmatched') {
    return query.where('citations.reference_book_id', 'is', null);
  }
  else {
    return query;
  }
};

// By author, then title, then id, so pages don't overlap; citations with no author (an "Ibid.",
// a note the model couldn't attribute) after the rest
const sortedByAuthorAndTitle = <O>() => (query: DbSelectQuery<'citations', O>) => (
  query
    .orderBy(sql`citations.author = ''`)
    .orderBy('citations.author')
    .orderBy('citations.title')
    .orderBy('citations.id')
);

export const CitationScopes = {
  citesBook, citesPage, matchingSearch, inBook, withMatch, sortedByAuthorAndTitle,
};
