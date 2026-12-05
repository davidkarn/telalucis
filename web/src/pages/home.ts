// The home page (/): a search to begin with, of the books' text or of their
// titles and authors; the key works (core/featured_works.ts); the works the
// library cites most; and ways into its Latin works, journals and authors.
// An old link to the library's listing (/?q=, /?page=) is sent on to it.
import { createElement as __, useState } from 'react'
import { Link, Navigate, useNavigate, useSearchParams } from 'react-router'
import { useQuery } from '@tanstack/react-query'
import { match } from 'ts-pattern'
import { ArrowRight, Search } from 'lucide-react'
import type { BookSummary } from '../api'
import { booksQuery, journalsQuery, mostCitedQuery } from '../queries'
import { FEATURED_WORKS, type FeaturedWork } from '../core/featured_works'
import { journalPath, journalYears } from '../core/journals'
import { Header } from '../components/header'
import { formatCount, useDocumentTitle } from '../lib'
import './library.scss'
import './home.scss'

// A section's list on its way (the spinner is the whole page's)
const Loading = () => __('p', {className: 'home-loading'}, 'Loading…');

const bookPath = (id: string): string => `/books/${encodeURIComponent(id)}`;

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
        __(Explore, {}),
      )
    );
  }
}

// The site's name, what it is, and the search to begin with: of the books'
// text (/search), or of their titles and authors (/library)
function Hero() {
  const navigate        = useNavigate();
  const count           = useBookCount();
  const [draft, setDraft] = useState('');
  const term            = draft.trim();
  const go              = (path: string) => navigate(`${path}?${new URLSearchParams({q: term})}`);

  return (
    __('section', {className: 'home-hero'},
      __('div', {className: 'home-hero-inner'},
        __('h1', {}, 'Tela Lucis'),
        __('p', {className: 'home-lead'},
          'The sources of the Christian intellectual tradition, linked by their citations: '
          + 'follow a footnote to the page it cites, or a work to the books that cite it.'
        ),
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
              placeholder:  'grace and nature, the soul as form of the body…',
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
        __('p', {}, 'The works at the centre of the library, which the others cite most.'),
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
      __('p', {className: 'featured-description'}, work.description),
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
        __('p', {}, 'The works the footnotes across the library cite most often.'),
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
