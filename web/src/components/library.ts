import { createElement as __ } from 'react'
import { Link, useNavigate, useSearchParams } from 'react-router'
import { keepPreviousData, useQuery } from '@tanstack/react-query'
import { booksQuery } from '../queries'
import { match } from 'ts-pattern';
import { assertCond } from '../lib';
import Pager from './pager';
import { SearchBox, useSearchQuery } from './search_box';
import '../pages/library.scss';
import { LoadingSpinner } from './loading_spinner'
import { workPath } from '../core/works';

const PAGE_LENGTH = 20

// A page of books, searchable (?q=) and paged (?page=): the whole library, or with authorId, one
// author's books, or with journalIssueId, a journal issue's articles (counted as articles), or
// with language, the books in it ('la'), or with categoryIds, those in every one of them.
// heading: the page's title, and subheading what's under it; searchLabel: the search box's
// placeholder, what it searches.
export const Library = ({heading, subheading, authorId, journalIssueId, language, categoryIds, searchLabel}: {
  heading: React.ReactNode,
  subheading?: React.ReactNode,
  authorId?: string,
  journalIssueId?: string,
  language?: string,
  categoryIds?: string[],
  searchLabel: string,
}) => {
  const navigate                        = useNavigate();
  const [searchParams]                  = useSearchParams();

  const query = useSearchQuery();
  const page  = Math.max(1, Number(searchParams.get('page')) || 1);

  const booksResult = useQuery({
    ...booksQuery({
      offset: (page - 1) * PAGE_LENGTH,
      length: PAGE_LENGTH,
      query,
      ...(authorId === undefined ? {} : {authorId}),
      ...(journalIssueId === undefined ? {} : {journalIssueId}),
      ...(language === undefined ? {} : {language}),
      ...(categoryIds === undefined ? {} : {categoryIds}),
    }),
    placeholderData: keepPreviousData,
  });

  const books   = booksResult.data ?? null;
  const error   = booksResult.error?.message ?? null;
  const loading = booksResult.isFetching;

  const pageCount = books ? Math.ceil(books.meta.count / PAGE_LENGTH) : 0;
  const things    = journalIssueId === undefined ? 'books' : 'articles';
  // the page's other parameters (its search, a filter) kept
  const pageHref  = (n: number) => {
    const params = new URLSearchParams(searchParams);
    params.set('page', String(n));
    return '?' + params.toString();
  };

  return (
    __('section', {className: 'page-body' + (loading && books ? ' loading' : '')},
      match<boolean, React.ReactElement>(true)
        .with(!!error, () => __('p', {className: "error"}, "Couldn't load books: ", error))
        .with(!books, () => __(LoadingSpinner, {}))
        .otherwise(() => (
          assertCond(books !== null),
          __('section', {className: 'home-library'},
            __('div', {className: 'library-header'},
              __('h1', {}, heading),
              subheading && __('div', {className: 'library-subheading'}, subheading),
              __('div', {className: 'library-toolbar'},
                __(SearchBox, {label: searchLabel}),
                __('div', {className: 'spacer'}),
                __('div', {className: 'showing-info'},
                  match<boolean, string>(true)
                    .with(books.meta.count === 0, () => (
                      query ? 'No ' + things + ' match “' + query + '”.' : 'No ' + things + '.'
                    ))
                    .with(books.items.length === 0, () => 'No ' + things + ' on this page.')
                    .otherwise(() => (
                      'Showing ' + ((page - 1) * PAGE_LENGTH + 1)
                        + '–' + ((page - 1) * PAGE_LENGTH + books.items.length)
                        + ' of ' + books.meta.count
                        + (query ? ' ' + things + ' matching “' + query + '”.' : ' ' + things + '.')
                    ))
                )
              ),
            ),
            __('ol', {className: "bookshelf"},
              books.items.map(book => (
                __('li', {key: book.id, className: 'book-card', onClick: () => {
                  navigate(workPath(book.id));
                }},
                  __('div', {className: 'book-details'},
                    __('span', {className: "title"},
                      __(Link, {to: workPath(book.id)}, book.title)
                    ),
                    __('span', {className: "author"}, book.author),
                    __('div', {className: 'spacer'}),
                    __('hr', {}),
                    __('div', {className: 'book-stats'},
                      __('div', {className: 'stat'},
                        __('div', {className: 'stat-label'}, 'pages'),
                        __('span', {}, book.pageCount)
                      ),
                      __('div', {className: 'stat'},
                        __('div', {className: 'stat-label'}, 'cited by'),
                        __('span', {}, book.citedByCount)
                      ),
                    )
                  )
                )
              )),
            ),
            __(Pager, {page, pageCount, hrefFor: pageHref})
          )
        ))
    )
  );
};
