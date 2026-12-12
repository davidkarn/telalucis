import { sql } from 'kysely';
import { likePattern, type DbSelectQuery } from './model_utils.js';
import { AlternateIdsSql } from './alternate_ids.js';

export const CITATION_PARTS = 8;
export const CITATION_RANGE = Array.from({ length: CITATION_PARTS }, (_, i) => i + 1);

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
  citesBook, matchingSearch, inBook, withMatch, sortedByAuthorAndTitle,
};
