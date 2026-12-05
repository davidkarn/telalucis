// A work's own page (/works/<book id>), opened from the library, an author's
// or journal issue's listing, the search and the home page: its title,
// authors and categories, its table of contents, each entry opening the
// reader at its page (or the first page, to begin); for a journal article,
// its journal and issue and the issue's other articles; and the works linked
// to it by citations: those citing it most, those it cites most, and the most
// cited in its subjects.
import { createElement as __ } from 'react'
import { Link, useParams } from 'react-router'
import { useQuery } from '@tanstack/react-query'
import { match } from 'ts-pattern'
import { BookOpen, ExternalLink } from 'lucide-react'
import { type Book, type BookOverview, type OverviewBook } from '../api'
import { bookOverviewQuery, bookQuery, booksQuery } from '../queries'
import { openBooksPath } from '../core/open_books'
import { workPath } from '../core/works'
import { categoryPath } from '../core/categories'
import { issueTitle, journalIssuePath, journalPath } from '../core/journals'
import { Header } from '../components/header'
import { LoadingSpinner } from '../components/loading_spinner'
import { TableOfContents } from '../components/table_of_contents'
import { formatCount, useDocumentTitle } from '../lib'
import './library.scss'
import './work.scss'

// How many works each list of linked works shows
const LISTED = 8;

// The groups of categories shown, in this order (others after them)
const GROUP_ORDER = ['Subject', 'School of thought', 'Genre', 'Era', 'Language'];

// What a language code is called
const LANGUAGES: Record<string, string> = { en: 'English', la: 'Latin', fr: 'French', it: 'Italian', de: 'German' };

// "1 citation", "12 citations"
// "cited once", "cited 12 times"
const timesCited = (n: number): string => (n === 1 ? 'cited once' : `cited ${formatCount(n)} times`);

const citations = (n: number): string => `${formatCount(n)} ${n === 1 ? 'citation' : 'citations'}`;

const readerPath = (bookId: string, pageId?: number, volume?: number): string => (
  openBooksPath([{bookId, ...(pageId === undefined ? {} : {pageId}), ...(volume === undefined ? {} : {volume})}])
);

export default function WorkPage() {
  const bookId = useParams()['bookId'] ?? '';
  const book   = useQuery(bookQuery(bookId));
  useDocumentTitle(book.data === undefined ? 'Tela Lucis' : `Tela Lucis - ${book.data.title}`);

  return (
    __('main', {className: 'work-page'},
      __(Header, {}),
      match(book)
        .with({status: 'pending'}, () => __(LoadingSpinner, {}))
        // (no such work, or one withheld: the API's message says which)
        .with({status: 'error'}, (b) => __('p', {className: 'work-notice error'}, b.error.message))
        .otherwise((b) => __(Work, {book: b.data}))
    )
  );
}

function Work({book}: {book: Book}) {
  const overview = useQuery(bookOverviewQuery(book.id, LISTED));
  const data     = overview.data;

  return (
    __('div', {className: 'work-layout'},
      __(WorkHeader, {book, overview: data}),
      __('div', {className: 'work-columns'},
        __('div', {className: 'work-main'},
          __('section', {className: 'work-contents'},
            __('h2', {}, 'Contents'),
            book.contents.length > 0
              ? __(TableOfContents, {
                contents:    book.contents,
                volumes:     book.volumes,
                volume:      book.volume,
                hrefForPage: (pageId: number, volume?: number) => readerPath(book.id, pageId, volume),
              })
              : __(Link, {className: 'work-begin', to: readerPath(book.id)}, 'Begin reading'),
          ),
          // the most cited in its subjects, under its contents, across that column
          data !== undefined && data.related.length > 0 && __(RelatedWorks, {overview: data}),
        ),
        __('aside', {className: 'work-aside'},
          book.journalIssue !== null && __(JournalPanel, {book}),
          match(overview)
            .with({status: 'pending'}, () => __('p', {className: 'muted'}, 'Loading the works linked to it…'))
            .with({status: 'error'}, (o) => __('p', {className: 'error'}, "Couldn't load the works linked to it: ", o.error.message))
            .otherwise((o) => __(LinkedWorks, {overview: o.data})),
        ),
      )
    )
  );
}

// Its title, authors, the facts of it, its categories, and the way into it
function WorkHeader({book, overview}: {book: Book, overview: BookOverview | undefined}) {
  const authors    = overview?.authors ?? [];
  const categories = [...(overview?.categories ?? [])]
    .filter((c) => c.group !== 'Audience' && c.group !== 'Religious affiliation')
    .sort((a, b) => rank(a.group) - rank(b.group));
  const latin      = book.parallelTexts.filter((t) => t.language !== book.language);

  return (
    __('header', {className: 'work-header'},
      book.journalIssue !== null && __('div', {className: 'work-breadcrumb'},
        __(Link, {to: journalPath(book.journalIssue.journalId)}, book.journalIssue.journalName),
        ' › ',
        __(Link, {to: journalIssuePath(book.journalIssue.journalId, book.journalIssue.id)}, issueTitle(book.journalIssue)),
      ),
      __('h1', {}, book.title),
      __('p', {className: 'work-byline'},
        authors.length > 0
          ? authors.map((a, i) => __('span', {key: a.id},
            i > 0 && ', ',
            __(Link, {to: `/authors/${encodeURIComponent(a.id)}`}, a.name)))
          : book.author,
        overview?.translator != null && overview.translator.length > 0
          && __('span', {className: 'muted'}, ` · translated by ${overview.translator}`),
      ),
      __('div', {className: 'work-actions'},
        __(Link, {className: 'work-read', to: readerPath(book.id)},
          __(BookOpen, {size: 18, 'aria-hidden': true}), 'Start reading'),
        book.url !== undefined && book.url !== null && __('a', {className: 'work-source', href: book.url, rel: 'noopener'},
          'Source', __(ExternalLink, {size: 14, 'aria-hidden': true})),
      ),
      __('dl', {className: 'work-facts'},
        fact('Pages', formatCount(book.pageCount)),
        fact('Cited', book.citedByCount === 1 ? 'once' : `${formatCount(book.citedByCount)} times`),
        book.language !== null && fact('Language', LANGUAGES[book.language] ?? book.language),
        book.collection !== null && fact('In', book.collection.firstVolume === book.collection.lastVolume
          ? `${book.collection.name}, vol. ${book.collection.firstVolume}`
          : `${book.collection.name}, vols. ${book.collection.firstVolume}–${book.collection.lastVolume}`),
        latin.length > 0 && fact('Alternate language', latin.map((t) => `${LANGUAGES[t.language] ?? t.language} (${t.source})`).join(', ')),
      ),
      categories.length > 0 && __('ul', {className: 'work-categories'},
        categories.map((c) => __('li', {key: c.id},
          __(Link, {to: categoryPath(c.id), title: `More in ${c.name}`},
            __('span', {className: 'category-group'}, c.group), c.name))),
      ),
    )
  );
}

const rank = (group: string): number => {
  const i = GROUP_ORDER.indexOf(group);
  return i < 0 ? GROUP_ORDER.length : i;
};

const fact = (term: string, value: string) => (
  __('div', {key: term, className: 'work-fact'}, __('dt', {}, term), __('dd', {}, value))
);

// For a journal article: its journal and issue, and the issue's other articles
function JournalPanel({book}: {book: Book}) {
  const issue    = book.journalIssue!;
  const articles = useQuery(booksQuery({offset: 0, length: 30, query: '', journalIssueId: issue.id}));
  const others   = (articles.data?.items ?? []).filter((a) => a.id !== book.id);

  return (
    __('section', {className: 'work-panel'},
      __('h2', {}, 'In this issue'),
      __('p', {className: 'work-panel-intro'},
        __(Link, {to: journalPath(issue.journalId)}, issue.journalName), ', ',
        __(Link, {to: journalIssuePath(issue.journalId, issue.id)}, issueTitle(issue)),
      ),
      match(articles)
        .with({status: 'pending'}, () => __('p', {className: 'muted'}, 'Loading…'))
        .with({status: 'error'}, (a) => __('p', {className: 'error'}, a.error.message))
        .otherwise(() => others.length === 0
          ? __('p', {className: 'muted'}, 'No other articles.')
          : __('ul', {className: 'work-list'},
            others.map((a) => __('li', {key: a.id},
              __(Link, {to: workPath(a.id)}, a.title),
              a.author.length > 0 && __('span', {className: 'work-list-author'}, a.author),
            )),
          )),
      __(Link, {className: 'work-panel-more', to: journalPath(issue.journalId)}, `All of ${issue.journalName}`),
    )
  );
}

// The works citing it most and those it cites most: each list only when it
// has works
function LinkedWorks({overview}: {overview: BookOverview}) {
  return (
    __('div', {className: 'work-linked'},
      overview.citedBy.length > 0 && __(WorkList, {
        heading: 'Cited most by', books: overview.citedBy, count: timesCited,
      }),
      overview.cites.length > 0 && __(WorkList, {
        heading: 'Cites most', books: overview.cites, count: citations,
      }),
    )
  );
}

// The most cited works in its subjects, in as many columns as fit
function RelatedWorks({overview}: {overview: BookOverview}) {
  const subjects = overview.categories
    .filter((c) => c.group === 'Subject' || c.group === 'School of thought').map((c) => c.name);

  return __(WorkList, {
    heading: subjects.length > 0 ? `Most cited in ${subjects.join(', ')}` : 'Most cited in its subjects',
    books:   overview.related,
    count:   timesCited,
    wide:    true,
  });
}

function WorkList({heading, books, count, wide = false}: {
  heading: string, books: OverviewBook[], count: (n: number) => string, wide?: boolean,
}) {
  return (
    __('section', {className: 'work-panel'},
      __('h2', {}, heading),
      __('ol', {className: 'work-list' + (wide ? ' wide' : '')},
        books.map((b) => __('li', {key: b.id},
          __(Link, {to: workPath(b.id)}, b.title),
          __('span', {className: 'work-list-author'},
            b.author.length > 0 ? `${b.author} · ${count(b.count)}` : count(b.count)),
        )),
      ),
    )
  );
}
