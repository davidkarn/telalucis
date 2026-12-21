// The home page (/): a search to begin with, of the books' text or of their
// titles and authors; the key works (core/featured_works.ts); the works the
// library cites most; its subjects and schools of thought with the most
// books, and ways to browse its other categories; and ways into its Latin
// works, journals and authors.
// An old link to the library's listing (/?q=, /?page=) is sent on to it.
import { createElement as __, useState } from 'react'
import { Link, Navigate, useNavigate, useSearchParams } from 'react-router'
import { useQuery } from '@tanstack/react-query'
import { match } from 'ts-pattern'
import { ArrowRight, Search } from 'lucide-react'
import type { BookSummary, GroupOfCategories } from '../api'
import { booksQuery, categoryGroupsQuery, journalsQuery, mostCitedQuery } from '../queries'
import { categoryGroupPath, categoryPath } from '../core/categories'
import { FEATURED_WORKS, type FeaturedWork } from '../core/featured_works'
import { journalPath, journalYears } from '../core/journals'
import { workPath } from '../core/works'
import { Header } from '../components/header'
import { formatCount, useDocumentTitle } from '../lib'
import './library.scss'
import './home.scss'

// A section's list on its way (the spinner is the whole page's)
const Loading = () => __('p', {className: 'home-loading'}, 'Loading…');

const bookPath = workPath;

// How many books there are (of a language), from a page of one
const useBookCount = (language?: string): number | null => (
  useQuery(booksQuery({offset: 0, length: 1, query: '', ...(language === undefined ? {} : {language})}))
    .data?.meta.count ?? null
);

export default function HomePage() {
  const [searchParams] = useSearchParams();
  useDocumentTitle('Tela Lucis');

  if (searchParams.has('q') || searchParams.has('page')) {
    return __(Navigate, {to: `/library?${searchParams}`, replace: true});
  }
  else {
    return (
      __('main', {className: 'home-page'},
        __(Header, {}),
        __(Hero, {}),
        __(KeyWorks, {}),
        __(MostCited, {}),
        __(TopCategories, {}),
        __(Explore, {}),
      )
    );
  }
}

// The search to begin with: of the books' text (/search), or of their titles
// and authors (/library)
function Hero() {
  const navigate        = useNavigate();
  const count           = useBookCount();
  const [draft, setDraft] = useState('');
  const term            = draft.trim();
  const go              = (path: string) => navigate(`${path}?${new URLSearchParams({q: term})}`);

  return (
    __('section', {className: 'home-hero'},
      __('div', {className: 'home-hero-inner'},
        __('form', {
          className: 'home-search',
          role:      'search',
          onSubmit:  (e: React.FormEvent) => {
            e.preventDefault();
            if (term.length > 0) {
              go('/search');
            }
          },
        },
          __('label', {className: 'home-search-input'},
            __(Search, {size: 20, 'aria-hidden': true}),
            __('input', {
              type:         'search',
              name:         'q',
              placeholder:  'Search the library',
              'aria-label': 'Search the library',
              maxLength:    500,
              value:        draft,
              onChange:     (e: React.ChangeEvent<HTMLInputElement>) => setDraft(e.target.value),
            }),
          ),
          __('div', {className: 'home-search-actions'},
            __('button', {type: 'submit', className: 'primary', disabled: term.length === 0}, 'Search the texts'),
            __('button', {type: 'button', disabled: term.length === 0, onClick: () => go('/library')},
              'Find titles and authors'),
          ),
        ),
        __('p', {className: 'home-search-hint'},
          count === null
            ? 'Search every page by its words and meaning, or look a work up by its title or author.'
            : `Search every page of ${formatCount(count)} works by their words and meaning, `
              + 'or look a work up by its title or author.'
        ),
      )
    )
  );
}

function KeyWorks() {
  return (
    __('section', {className: 'home-section'},
      __('div', {className: 'home-section-heading'},
        __('h2', {}, 'Key works'),
      ),
      __('ul', {className: 'featured-grid'},
        FEATURED_WORKS.map((work) => __(FeaturedCard, {key: work.key, work})),
      )
    )
  );
}

function FeaturedCard({work}: {work: FeaturedWork}) {
  return (
    __('li', {className: `featured-card featured-${work.key}`},
      __('div', {className: 'featured-kind'}, work.kind),
      __('h3', {}, work.name),
      __('ul', {className: 'featured-works'},
        work.works.map((w) => __('li', {key: w.href}, __(Link, {to: w.href}, w.label))),
      ),
      work.more.length > 0 && __('div', {className: 'featured-more'},
        work.more.map((m) => __(Link, {key: m.href, to: m.href}, m.label, __(ArrowRight, {size: 14, 'aria-hidden': true}))),
      ),
    )
  );
}

// The works the library's citations cite most
function MostCited() {
  const cited = useQuery(mostCitedQuery({length: 12}));

  return (
    __('section', {className: 'home-section'},
      __('div', {className: 'home-section-heading'},
        __('h2', {}, 'Most cited'),
      ),
      match(cited)
        .with({status: 'pending'}, () => __(Loading, {}))
        .with({status: 'error'}, (c) => __('p', {className: 'error'}, "Couldn't load the most-cited works: ", c.error.message))
        .otherwise((c) => __(CitedList, {books: c.data.items, className: 'cited-list'}))
    )
  );
}

// Books ranked by how often they're cited, with their counts
function CitedList({books, className}: {books: BookSummary[], className: string}) {
  return (
    __('ol', {className},
      books.map((b, i) => (
        __('li', {key: b.id},
          __('span', {className: 'cited-rank'}, i + 1),
          __('span', {className: 'cited-work'},
            __(Link, {to: bookPath(b.id)}, b.title),
            __('span', {className: 'cited-author'}, b.author),
          ),
          __('span', {className: 'cited-count', title: `Cited ${formatCount(b.citedByCount)} times`},
            formatCount(b.citedByCount)),
        )
      ))
    )
  );
}

// The groups whose categories the home page lists, the most books first (CATEGORIES_SHOWN of
// each), with what to call all of a group's
const TOP_CATEGORY_GROUPS = [
  {name: 'Subject', all: 'All subjects'},
  {name: 'School of thought', all: 'All schools of thought'},
];
const CATEGORIES_SHOWN    = 10;

// The groups to browse by beneath them, each a page of its categories (pages/categories.ts)
const BROWSE_BY = [
  {name: 'Era', label: 'By era'},
  {name: 'Audience', label: 'By audience'},
  {name: 'School of thought', label: 'By school of thought'},
];

// The subjects and schools of thought with the most books, and ways to browse the others
function TopCategories() {
  const result = useQuery(categoryGroupsQuery(TOP_CATEGORY_GROUPS.map((g) => g.name), CATEGORIES_SHOWN));

  return (
    __('section', {className: 'home-section'},
      __('div', {className: 'home-section-heading'},
        __('h2', {}, 'Browse by subject'),
      ),
      match(result)
        .with({status: 'pending'}, () => __(Loading, {}))
        .with({status: 'error'}, (r) => __('p', {className: 'error'}, "Couldn't load the categories: ", r.error.message))
        .otherwise((r) => (
          __('div', {className: 'explore-grid top-categories'},
            r.data.groups.map((group) => __(CategoryPanel, {key: group.name, group})),
          )
        )),
      __('nav', {className: 'browse-by', 'aria-label': 'Browse the categories'},
        __('span', {className: 'browse-by-label'}, 'Browse'),
        BROWSE_BY.map((b) => __(Link, {key: b.name, to: categoryGroupPath(b.name)}, b.label)),
        __(Link, {to: categoryGroupPath()}, 'All categories'),
      ),
    )
  );
}

// A group's categories with the most books, each with how many, and a link to all of them
function CategoryPanel({group}: {group: GroupOfCategories}) {
  const all = TOP_CATEGORY_GROUPS.find((g) => g.name === group.name)?.all ?? `All of ${group.name}`;

  return (
    __('article', {className: 'explore-panel'},
      __('h3', {}, group.name),
      __('ol', {className: 'category-ranks'},
        group.categories.map((c) => (
          __('li', {key: c.id},
            __(Link, {to: categoryPath(c.id)}, c.name),
            __('span', {className: 'category-rank-count', title: `${formatCount(c.bookCount)} works`},
              formatCount(c.bookCount)),
          )
        ))
      ),
      __(Link, {className: 'explore-all', to: categoryGroupPath(group.name)},
        all, __(ArrowRight, {size: 14, 'aria-hidden': true})),
    )
  );
}

// Ways into the collection: its Latin works, its journals, its authors
function Explore() {
  const latinCount = useBookCount('la');
  const latin      = useQuery(mostCitedQuery({length: 5, language: 'la'}));
  const journals   = useQuery(journalsQuery());
  const shown      = [...(journals.data?.items ?? [])].sort((a, b) => b.articleCount - a.articleCount).slice(0, 5);

  return (
    __('section', {className: 'home-section'},
      __('div', {className: 'home-section-heading'},
        __('h2', {}, 'Explore the collection'),
      ),
      __('div', {className: 'explore-grid'},
        __('article', {className: 'explore-panel'},
          __('h3', {}, 'Latin works'),
          __('p', {className: 'explore-intro'},
            latinCount === null ? 'Works in Latin' : `${formatCount(latinCount)} works in Latin`,
            ', among them the Patrologia Latina. The most cited:'),
          match(latin)
            .with({status: 'pending'}, () => __(Loading, {}))
            .with({status: 'error'}, (l) => __('p', {className: 'error'}, l.error.message))
            .otherwise((l) => __(CitedList, {books: l.data.items, className: 'cited-list compact'})),
          __(Link, {className: 'explore-all', to: '/library/latin'},
            'All Latin works', __(ArrowRight, {size: 14, 'aria-hidden': true})),
        ),
        __('article', {className: 'explore-panel'},
          __('h3', {}, 'Journals'),
          __('p', {className: 'explore-intro'},
            journals.data === undefined
              ? 'Theological and philosophical journals, issue by issue.'
              : `${formatCount(journals.data.items.length)} theological and philosophical journals, `
                + 'issue by issue. The largest:'),
          match(journals)
            .with({status: 'pending'}, () => __(Loading, {}))
            .with({status: 'error'}, (j) => __('p', {className: 'error'}, j.error.message))
            .otherwise(() => (
              __('ul', {className: 'journal-list'},
                shown.map((j) => (
                  __('li', {key: j.id},
                    __(Link, {to: journalPath(j.id)}, j.name),
                    __('span', {className: 'journal-years'}, journalYears(j)),
                  )
                ))
              )
            )),
          __(Link, {className: 'explore-all', to: '/journals'},
            'All journals', __(ArrowRight, {size: 14, 'aria-hidden': true})),
        ),
        __('article', {className: 'explore-panel'},
          __('h3', {}, 'The library'),
          __('p', {className: 'explore-intro'}, 'Browse every work, or the authors who wrote them.'),
          __('ul', {className: 'explore-links'},
            __('li', {}, __(Link, {to: '/library'}, 'Every work, by title')),
            __('li', {}, __(Link, {to: '/authors'}, 'Works by author')),
            __('li', {}, __(Link, {to: '/search'}, 'Search the texts')),
          ),
        ),
      )
    )
  );
}
