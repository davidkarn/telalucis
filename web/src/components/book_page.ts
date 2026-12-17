import { createElement as __, useCallback, useEffect, useMemo, useRef, useState } from 'react'
import './book_page.scss';
import { keepPreviousData, useQuery, type DefinedUseQueryResult, type UseQueryResult } from '@tanstack/react-query';
import { type Book, type BookPage, type ParallelText, type Citation, type CitingBook, type PageBlock, type JournalIssueSummary, type Note } from '../api';
import { citationSourcePageQuery, currentUserQuery, pageCitationsQuery, pageNotesQuery, pageWordsQuery, parallelWordsQuery } from '../queries';
import { match, P } from 'ts-pattern';
import { assertCond } from '../lib';
import BookPager from './book_pager';
import { Link } from 'react-router';
import {
  ArrowLeftToLine, ArrowRightToLine, ChevronDown, ChevronLeft, ChevronRight,
  SquareSplitHorizontal, TableOfContents as ContentsIcon, X,
} from 'lucide-react';
import { formatLocations } from '../core/page_rendering';
import { highlightFootnote, stripUnhighlightedBlocks } from '../core/citations';
import { TableOfContents } from './table_of_contents';
import { pagesOnly, pageVolumes } from '../core/page_order'
import { chapterOfPage, citingAuthorsSummaryForMany, verseRows } from '../core/bible_page'
import { LoadingSpinner } from './loading_spinner'
import { EbookDownloads } from './ebook_downloads'
import { SourceLink } from './source_link'
import { languageName, ParallelPageView, parallelTextLabel } from './parallel_page'
import { LatinWords } from './latin_words'
import { NoteSelection } from './note_selection'
import { PageHtml } from './page_html'
import { noteAt, PageNotes, showNoteCard, useNoteRanges } from './page_notes'
import { useFootnoteLinks } from './footnote_links'
import { issueTitle, journalIssuePath, journalPath } from '../core/journals'
import { workPath } from '../core/works'

const MAX_CITATIONS_BEFORE_COLLAPSING = 3;


// a page's citations while they load: one array, so what's worked out from them isn't redone
const NO_CITATIONS: Citation[] = [];
// the reader's notes on a page, while they load or when signed out (likewise)
const NO_NOTES: Note[] = [];

// What a reader chose to see of a book with parallel texts: its own text alone, a parallel
// text alone, or the two side by side
type ParallelView =
  | {show: 'own'}
  | {show: 'parallel' | 'split', text: ParallelText};

// The view a reader last chose of a book ("split:<id>", "parallel:<id>"; a bare id, kept
// before a text could be shown alone, is "split"), kept in their browser; null when none, or
// when the browser keeps nothing
const parallelKey = (bookId: string) => `parallel-text:${bookId}`;

const storedParallelView = (bookId: string): string | null => {
  try {
    return localStorage.getItem(parallelKey(bookId));
  }
  catch {
    return null;
  }
};

const storeParallelView = (bookId: string, view: ParallelView): void => {
  try {
    if (view.show === 'own') {
      localStorage.removeItem(parallelKey(bookId));
    }
    else {
      localStorage.setItem(parallelKey(bookId), `${view.show}:${view.text.id}`);
    }
  }
  catch {
    // nothing kept: the choice lasts while the page is open
  }
};

// The view a stored choice names, of the book's parallel texts; its own text when it names
// none of them
const parallelViewOf = (stored: string | null, texts: ParallelText[]): ParallelView => {
  const [show, id] = match(stored?.split(':') ?? [])
    .with([P.union('parallel', 'split'), P.string], ([show, id]) => [show, id] as const)
    .with([P.string], ([id]) => ['split', id] as const)
    .otherwise(() => ['own', null] as const);
  const text       = texts.find((t) => t.id === id);

  if (show === 'own' || text === undefined) {
    return {show: 'own'};
  }
  else {
    return {show, text};
  }
};

// The view of the book shown, and choosing another
const useParallelView = (book: Book) => {
  const [choice, setChoice] = useState<{bookId: string, view: ParallelView} | null>(null);
  const view                = choice?.bookId === book.id
    ? choice.view
    : parallelViewOf(storedParallelView(book.id), book.parallelTexts);
  const choose              = (view: ParallelView) => {
    setChoice({bookId: book.id, view});
    storeParallelView(book.id, view);
  };

  return [view, choose] as const;
};

// A language's code as a button shows it ("LA"); "?" when it isn't known
const languageCode = (code: string | null): string => (code ?? '?').toUpperCase();

// The choice of the book's own text, each parallel text, or the book's and a parallel text side
// by side (the first, or the one shown alone). Only two languages fit for now: one split button
// would need to become a choice of the text beside the book's for more.
function ParallelChoice({book, view, choose}: {
  book: Book,
  view: ParallelView,
  choose: (view: ParallelView) => void,
}) {
  const splitText = view.show === 'own' ? book.parallelTexts[0]! : view.text;
  const isShown   = (text: ParallelText) => view.show === 'parallel' && view.text.id === text.id;

  return (
    __('div', {className: 'parallel-choice', role: 'group', 'aria-label': 'Languages shown'},
      __('button', {
        type:           'button',
        className:      view.show === 'own' ? 'chosen' : '',
        'aria-pressed': view.show === 'own',
        title:          book.language === null ? "The book's text" : languageName(book.language),
        'data-label':   languageCode(book.language),
        onClick:        () => choose({show: 'own'}),
      }, languageCode(book.language)),
      book.parallelTexts.map((text) => (
        __('button', {
          key:            text.id,
          type:           'button',
          className:      isShown(text) ? 'chosen' : '',
          'aria-pressed': isShown(text),
          title:          parallelTextLabel(text),
          'data-label':   languageCode(text.language),
          onClick:        () => choose({show: 'parallel', text}),
        }, languageCode(text.language))
      )),
      __('button', {
        type:           'button',
        className:      'split' + (view.show === 'split' ? ' chosen' : ''),
        'aria-pressed': view.show === 'split',
        'aria-label':   `Side by side with the ${parallelTextLabel(splitText)}`,
        title:          `Side by side with the ${parallelTextLabel(splitText)}`,
        onClick:        () => choose({show: 'split', text: splitText}),
      }, __(SquareSplitHorizontal, {size: 14})),
    )
  );
}

export const BookPageView = ({
  book, index, pageId, hrefForPage, hrefForCitingBook, hrefForCitedBook, hrefToClose, showCitedBy,
  pageResult, citationsResult
}: {
  book: Book,
  index: number,
  pageId: number,
  // a page of the volume open, or of `volume`
  hrefForPage: (pageId: number, volume?: number) => string,
  hrefForCitingBook: (bookId: string, pageId: number) => string,
  // a book a footnote cites, opened alone in place of the books open: at the page cited, else
  // its first
  hrefForCitedBook: (bookId: string, pageId: number | null) => string,
  hrefToClose?: string,
  // the "Cited by" aside, shown only in the rightmost of several open columns
  showCitedBy: boolean,
  pageResult: UseQueryResult<BookPage, Error>,
  citationsResult: DefinedUseQueryResult<unknown, Error>
}) => {
  const allPages = pagesOnly(book.pageOrder);
  // for a book listing every volume's pages, the volume of each
  const volumeOf = pageVolumes(book.pageOrder, book.volumes);
  
  const page       = pageResult.data ?? null;
  const error      = pageResult.error?.message ?? null;
  const loading    = pageResult.isPlaceholderData;

  const citations        = citationsResult.data ?? null;
  const foreignCitations = citations?.foreignCitations ?? NO_CITATIONS;
  const citationsError   = citationsResult.error?.message ?? null;

  const headerBlocks = page?.blocks.filter((block) => block.label === 'PageHeader') ?? [];
  const bodyBlocks   = page?.blocks.filter((block) => block.label !== 'PageHeader') ?? [];
  const citingBooks  = useMemo(() => (
    new Map(citations?.foreignCitationTitles.map((b) => [b.bookId, b]) ?? [])
  ), [citations]);

  const thisPageIndex = allPages.findIndex(p => p.pageId === pageId);
  const nextEntry     = thisPageIndex >= 0 ? allPages[thisPageIndex + 1] : undefined;
  const prevEntry     = thisPageIndex > 0 ? allPages[thisPageIndex - 1] : undefined;
  // past either end of the volume: the nearest page of the next or previous volume
  const nextVolume    = book.volumes.find((v) => v.volume === book.volume + 1);
  const prevVolume    = book.volumes.find((v) => v.volume === book.volume - 1);
  const nextPage      = match({entry: nextEntry, volume: nextVolume})
    .with({entry: P.nonNullable}, ({entry}) => hrefForPage(entry.pageId, volumeOf.get(entry.pageId)))
    .with({volume: P.nonNullable}, ({volume}) => hrefForPage(volume.firstPageId, volume.volume))
    .otherwise(() => undefined);
  const prevPage      = match({entry: prevEntry, volume: prevVolume})
    .with({entry: P.nonNullable}, ({entry}) => hrefForPage(entry.pageId, volumeOf.get(entry.pageId)))
    .with({volume: P.nonNullable}, ({volume}) => hrefForPage(volume.lastPageId, volume.volume))
    .otherwise(() => undefined);

  // the pager or table of contents left of the page, hidden and shown by the first button of
  // the page header
  const [navigationOpen, setNavigationOpen] = useState(true);
  const navigationLabel                     = navigationOpen ? 'Hide navigation' : 'Show navigation';

  const [parallelView, chooseParallelView] = useParallelView(book);
  // the "Cited by" aside beside the page; a Bible's citations are beside their verses instead
  // (BiblePage)
  const sideColumn = showCitedBy && !book.isBible;
  // where the book came from and its e-book downloads: atop the side column, else under the
  // author
  const bookLinks  = __('div', {className: 'book-links'},
    __(SourceLink, {
      url:         book.url,
      pageId,
      // the book's first page, the one an archive.org url naming a page is to
      firstPageId: book.volumes[0]?.firstPageId ?? allPages[0]?.pageId ?? pageId,
    }),
    __(EbookDownloads, {bookId: book.id}),
  );
  // a parallel text shown, alone or beside the book's; null when the book's is shown alone
  const parallelShown                      = parallelView.show === 'own' ? null : parallelView;
  // Latin to look up, its words asked for beside the page and the parallel text themselves: the
  // book's own text, and a parallel text shown, when they're Latin (see latin_words.ts)
  const latinPage      = book.language === 'la' && !book.isBible;
  const latinParallel  = parallelShown !== null && parallelShown.text.language === 'la' && !book.isBible;
  const pageWords      = useQuery({...pageWordsQuery(book.id, pageId), enabled: latinPage});

  // a signed-in reader's notes on the page: their quotes marked on it, and
  // listed above its citations (see page_notes.ts); the one pointed at, else
  // the one chosen (on this page), marked more strongly
  const signedIn                  = useQuery(currentUserQuery()).data?.user != null;
  const pageNotes                 = useQuery({
    ...pageNotesQuery(book.id, page?.pageNumber ?? -1), enabled: signedIn && page !== null,
  }).data?.items ?? NO_NOTES;
  const pageText                  = useRef<HTMLDivElement>(null);
  const [pointedNote, pointNote]  = useState<string | null>(null);
  const [chosenNote, chooseNote]  = useState<{pageId: number, noteId: string} | null>(null);
  const activeNote                = pointedNote ?? (chosenNote?.pageId === pageId ? chosenNote.noteId : null);
  const noteRanges                = useNoteRanges(pageText, pageNotes, activeNote);
  // a footnote's marker going to the footnote, and its number back (see footnote_links.ts)
  const goToFootnote              = useFootnoteLinks(pageText, page);
  // a click on a quote marked (not one ending a selection) chooses its note
  const clickPageText             = (e: React.MouseEvent) => {
    const id = window.getSelection()?.isCollapsed === false ? null : noteAt(noteRanges, e.clientX, e.clientY);
    if (goToFootnote(e)) {
      return;
    }
    else if (id !== null) {
      chooseNote({pageId, noteId: id});
      showNoteCard(id);
    }
  };
  const parallelWords  = useQuery({
    ...parallelWordsQuery(book.id, parallelShown?.text.id ?? '', pageId), enabled: latinParallel,
  });

  return match<boolean, React.ReactElement>(true)
    .with(!!error, () => __('p', {className: "error"}, "Couldn't load this page: ", error))
    .with(!page, () => __(LoadingSpinner, {}))
    .otherwise(() => (
      assertCond(page !== null),
        __('div', {className: 'page-with-citations ' + (
          navigationOpen ? ' with-navigation' : ' without-navigation'
        )},
          navigationOpen && __(BookNavigation, {book, hrefForPage, pageId}),
          __('div', {className: 'full-page-layout' + (
            loading ? ' loading' : ''
          ) + (
            book.isBible ? ' bible-page-layout' : ''
          )},
              __('div', {className: 'page-header'},
                __('div', {className: 'page-header-item header-buttons'},
                  __(Link, {
                    to:           hrefForPage(pageId),
                    className:    'navigation-toggle',
                    title:        navigationLabel,
                    'aria-label': navigationLabel,
                    onClick:      (e: React.MouseEvent) => {
                      e.preventDefault();
                      setNavigationOpen(!navigationOpen);
                    },
                  },
                    navigationOpen ? __(ArrowLeftToLine, {}) : __(ArrowRightToLine, {})
                  ),
                  hrefToClose && (
                    __(Link, {
                      to:           hrefToClose,
                      className:    'close-button',
                      title:        'Close this book',
                      'aria-label': 'Close this book',
                    },
                      __(X, {})
                    )
                  )
                ),                
                headerBlocks.map((block) => (
                  __('div', {className: 'page-header-item'},
                    __(PageHtml, {html: block.html}),
                  )
                )),
                __('div', {className: 'spacer'}),
                __('div', {className: 'pager-buttons'},
                  prevPage && (
                    __(Link, {to: prevPage}, 
                      __('div', {className: 'pager-button'},
                        __(ChevronLeft, {}),
                        __('span', {}, 'previous'),
                      )
                    )
                  ),
                  nextPage && (
                    __(Link, {to: nextPage},
                      __('div', {className: 'pager-button'},
                        __('span', {}, 'next'),
                        __(ChevronRight, {})
                      )
                    )
                  )
                )
              ),
            __('header', {className: 'book-header'},
              __('div', {className: 'book-title-row'},
                __('h1', {className: 'book-title'}, __(Link, {to: workPath(book.id)}, book.title)),
                book.parallelTexts.length > 0 && !book.isBible && __(ParallelChoice, {
                  book, view: parallelView, choose: chooseParallelView,
                }),
              ),
              book.journalIssue !== null && __(JournalIssueLine, {issue: book.journalIssue}),
              book.collection !== null && __(CollectionLine, {collection: book.collection}),
              __('div', {className: 'book-author'},
                book.authors.length > 0
                  ? book.authors.map((a, i) => __('span', {key: a.id},
                    i > 0 && ', ',
                    __(Link, {to: `/authors/${encodeURIComponent(a.id)}`}, a.name)))
                  : book.author),
              !sideColumn && bookLinks,
            ),
            // text selected on the page can be kept as a note (see note_selection.ts); the
            // reader's notes' quotes are marked in it
            __('div', {className: 'page-text', ref: pageText, onClick: clickPageText, onKeyDown: goToFootnote},
            __(NoteSelection, {
              bookId: book.id, pageNumber: page.pageNumber, bookTitle: book.title, printedPageNumber: page.printedPageNumber,
            },
            match({isBible: book.isBible, empty: page.blocks.length === 0})
              .with({empty: true}, () => (
                __('article', {className: 'page'},
                  __('p', {className: 'muted'}, 'No text on this page.')
                )
              ))
              .with({isBible: true}, () => (
                // a new page starts with no verse's citations listed
                __(BiblePage, {
                  key: page.pageNumber, book, page, foreignCitations, citingBooks,
                  hrefForCitingBook, showCitedBy,
                  sourceSnippets: (citations as { sourceSnippets?: Record<string, string> } | null)?.sourceSnippets ?? {},
                })
              ))
              .with({isBible: false}, () => parallelShown !== null, () => (
                __(LatinWords, {sources: {page: latinPage ? pageWords : null, parallel: latinParallel ? parallelWords : null}},
                  __(ParallelPageView, {
                    bookId:      book.id,
                    page,
                    text:        parallelShown!.text,
                    alone:       parallelShown!.show === 'parallel',
                    renderBlock: (block: PageBlock, key: number) => (
                      __(Block, {key, block, hrefForCitedBook, latin: latinPage})
                    ),
                  })
                )
              ))
              .otherwise(() => (
                __(LatinWords, {sources: {page: latinPage ? pageWords : null, parallel: null}},
                  __('article', {className: 'page'},
                    bodyBlocks.map((block, i) => __(Block, {key: i, block, hrefForCitedBook, latin: latinPage}))
                  )
                )
              ))
            ),
            ),
          ),
          sideColumn && __('aside', {className: 'cited-by'},
            bookLinks,
            pageNotes.length > 0 && __(PageNotes, {
              notes:    pageNotes,
              ranges:   noteRanges,
              activeId: activeNote,
              bookTitle: book.title,
              onPoint:  pointNote,
              onChoose: (noteId: string) => chooseNote({pageId, noteId}),
            }),
            __('h2', {}, 'Cited by'),

            match({citations, error: citationsError})
              .with({error: P.string}, ({error}) => (
                __('p', {className: 'error'}, "Couldn't load the citations of this page: ", error)
              ))
              .with({citations: null}, () => __(LoadingSpinner, {}))
              .with({citations: {foreignCitations: []}}, () => (
                __('p', {className: 'muted'}, 'No other books in the collection cite this page.')
              ))
              .otherwise(() => (
                __('ul', {}, foreignCitations.map(
                  c => __(CitedBy, {
                    key: c.id,
                    citation: c,
                    citing: citingBooks.get(c.source.bookId),
                    hrefForCitingBook,
                    startCollapsed: foreignCitations.length > MAX_CITATIONS_BEFORE_COLLAPSING,
                    snippet:        citations?.sourceSnippets[c.id],
                  })
                ))
              ))
          )
        )
    ));
};

// A Bible's page (a chapter): a row per block, each verse beside the citations of it (those of
// the chapter but no verse on it beside its heading), shown only in the column showing citations
// (showCitedBy). Each verse's citations are summed up by author until it's clicked: then the text
// and citations share the width, the verse's citations listed over those of the verses below it,
// each with the citing book's words around it under its title and author (sourceSnippets), and
// one citation at a time can be expanded to show the page citing it.
function BiblePage({book, page, foreignCitations, citingBooks, hrefForCitingBook, showCitedBy, sourceSnippets}: {
  book: Book,
  page: BookPage,
  // [] while they load
  foreignCitations: Citation[],
  citingBooks: Map<string, CitingBook>,
  hrefForCitingBook: (bookId: string, pageId: number) => string,
  showCitedBy: boolean,
  // the citing books' words around each citation, by its id ({} while they load)
  sourceSnippets: Record<string, string>,
}) {
  // the page's headers are in the page header
  const rows = useMemo(() => verseRows(
    page.blocks.filter((block) => block.label !== 'PageHeader'),
    foreignCitations,
    chapterOfPage(book.contents, book.volumes, book.volume, page.pageNumber),
  ), [page, book, foreignCitations]);

  // the row whose citations are listed, and the citation expanded in it; scrollTo: the one
  // opened with its row (select), scrolled to once it's shown
  const [selected, setSelected]         = useState<number | null>(null);
  const [openCitation, setOpenCitation] = useState<string | null>(null);
  const [scrollTo, setScrollTo]         = useState<string | null>(null);

  const select = (i: number | null, openCitation?: string | null) => {
    setSelected(i);
    setOpenCitation(openCitation ?? null);
    setScrollTo(openCitation ?? null);
  };

  // the open citations panel closes on a press anywhere outside it (one on another verse's
  // citations then opens those)
  const panel = useRef<HTMLDivElement>(null);
  useEffect(() => {
    if (selected === null) {
      return undefined;
    }
    else {
      const closeOutside = (e: PointerEvent) => {
        if (panel.current !== null && !panel.current.contains(e.target as Node)) {
          select(null);
        }
      };
      document.addEventListener('pointerdown', closeOutside);
      return () => document.removeEventListener('pointerdown', closeOutside);
    }
  }, [selected]);
  const authorOf = (c: Citation) => {
    const citing = citingBooks.get(c.source.bookId);
    return citing?.author || citing?.title || c.source.bookId;
  };

  return (
    __('article', {className: 'page bible-page' + (selected === null ? '' : ' viewing-citations')},
      rows.map((row, i) => (
        __('div', {
          key:       i,
          className: 'verse-row verse-row-' + row.block.label + (selected === i ? ' selected' : ''),
        },
          __('div', {className: 'verse-text'},
            __(Block, {block: row.block})
          ),
          showCitedBy && __('div', {className: 'verse-citations'},
            match({count: row.citations.length, open: selected === i})
              .with({count: 0}, () => null)
              .with({open: true}, () => (
                __('div', {className: 'verse-citations-list', ref: panel},
                  __('button', {
                    type:         'button',
                    className:    'verse-citations-close',
                    title:        'Close these citations',
                    'aria-label': 'Close these citations',
                    onClick:      () => select(null),
                  }, __(X, {})),
                  __('ul', {},
                    row.citations.map((c) => __(CitedBy, {
                      key:      c.id,
                      citation: c,
                      citing:   citingBooks.get(c.source.bookId),
                      hrefForCitingBook,
                      snippet:  sourceSnippets[c.id],
                      open:     openCitation === c.id,
                      scrollTo: scrollTo === c.id,
                      onToggle: () => {
                        setOpenCitation(openCitation === c.id ? null : c.id);
                        setScrollTo(null);
                      },
                    }))
                  )
                )
              ))
              .with({count: P.when(v => v <= 5)}, () => (
                citingAuthorsSummaryForAFew(
                  row.citations,
                  authorOf,
                  citingBooks,
                  (citation) => () => select(i, citation.id)
                )
              ))
              .otherwise(() => (
                __('button', {
                  type:      'button',
                  className: 'verse-citations-summary',
                  'aria-label': 'Show the citations of this verse',
                  onClick:   () => select(i),
                }, citingAuthorsSummaryForMany(row.citations, authorOf))
              ))
          )
        )
      ))
    )
  );
}

const citingAuthorsSummaryForAFew = (
  citations: Citation[],
  authorOf: (citation: Citation) => string,
  citingBooks: Map<string, CitingBook>,  
  onClickFor: (citation: Citation) => () => void,
): ReactElement => {
  const tbl = new Map<string, Citation[]>();

  for (const c of citations) {
    const author = authorOf(c);
    tbl.set(author, (tbl.get(author) ?? []).concat(c));
  }

  const authors = Array.from(tbl.keys()).sort();
  
  return (
    __('div', {className: 'author-citation-groups'},
      authors.map(a => (
        __('div', {className: 'scripture-author-citations'},
          a, ' - ',
          Array.from(tbl.get(a)).map((citation, i) => [
            __(Link, {onClick: onClickFor(citation)},
              citingBooks.get(citation.source.bookId)?.title
            ),
            i === tbl.get(a).length - 1 ? '' : ', '
          ])
        )
      ))
    )
  );
};


// A block, its footnotes' citations listed under it: each citing a book in the collection a
// link to it (hrefForCitedBook)
// An article's journal and issue, each linked to its page: "The Thomist · Vol. 7, No. 3 · July 1944"
function JournalIssueLine({issue}: {issue: JournalIssueSummary}) {
  return (
    __('div', {className: 'book-journal'},
      __(Link, {to: journalPath(issue.journalId)}, issue.journalName),
      ' · ',
      __(Link, {to: journalIssuePath(issue.journalId, issue.id)}, issueTitle(issue)),
    )
  );
}

// The collection a book is printed in, and its volumes: "Patrologia Latina 158-159"
function CollectionLine({collection}: {collection: NonNullable<Book['collection']>}) {
  const volumes = collection.firstVolume === collection.lastVolume
    ? `${ collection.firstVolume }`
    : `${ collection.firstVolume }–${ collection.lastVolume }`;
  return __('div', {className: 'book-journal'}, `${ collection.name } ${ volumes }`);
}

function Block({block, hrefForCitedBook, latin = false}: {
  block: PageBlock,
  hrefForCitedBook?: (bookId: string, pageId: number | null) => string,
  // a Latin book's: its words marked to look them up (see latin_words.ts)
  latin?: boolean,
}) {
  return (
    __('div', {className: 'block block-' + block.label, ...(latin ? {'data-latin-source': 'page'} : {})},
      __(PageHtml, {html: block.html, latin}),
      block.citations.length > 0 && __('ul', {className: 'citations'},
        block.citations.map(c => {
          const text = [
            c.author && __('span', {key: 'author', className: 'author'}, c.author, ', '),
            __('cite', {key: 'title'}, c.title),
            c.locationsCited.length > 0 && ', ' + formatLocations(c.locationsCited),
          ];
          return __('li', {key: c.id},
            c.cited && hrefForCitedBook
              ? __(Link, {
                  to:        hrefForCitedBook(c.cited.bookId, c.cited.pageId),
                  className: 'cited-book-link',
                  title:     c.cited.pageId === null ? 'Open this book' : 'Open the page cited',
                }, text)
              : text
          );
        })
      )
    )
  );
}



// citing: the title and author of the book the citation is in
// Expanded and collapsed by itself (starting as startCollapsed says), or, given open and onToggle,
// by its parent (a Bible's verse's citations, one open at a time). scrollTo: scrolled into view
// when shown (or when it becomes true)
function CitedBy({
  citation, citing, hrefForCitingBook, startCollapsed = false, open, onToggle, scrollTo = false,
  snippet,
}: {
  citation: Citation,
  citing: CitingBook | undefined,
  hrefForCitingBook: (bookId: string, pageId: number) => string,
  startCollapsed?: boolean,
  open?: boolean,
  onToggle?: () => void,
  scrollTo?: boolean,
  // the citing book's words around the footnote's marker, under its title and author
  snippet?: string | undefined,
}) {
  const item = useRef<HTMLLIElement>(null);
  useEffect(() => {
    if (scrollTo) {
      item.current?.scrollIntoView({behavior: 'smooth', block: 'start'});
    }
  }, [scrollTo]);

  const source                  = citation.source;
  const [ownCollapsed, setOwn]  = useState(startCollapsed);
  const collapsed               = open === undefined ? ownCollapsed : !open;
  const toggle                  = onToggle ?? (() => setOwn(!ownCollapsed));

  return (
    __('li', {className: 'cited-by-item' + (collapsed ? ' collapsed' : ''), ref: item},
      __('div', {
        className: 'cited-by-heading',
        role: 'button',
        tabIndex: 0,
        'aria-expanded': !collapsed,
        onClick: toggle,
        onKeyDown: (e: React.KeyboardEvent) => {
          if (e.key === 'Enter' || e.key === ' ') {
            e.preventDefault();
            toggle();
          }
        },
      },
        __('div', {className: 'cited-by-names'},
          __(Link, {
            to: hrefForCitingBook(source.bookId, Number(source.footnotePage)),
            onClick: (e: React.MouseEvent) => e.stopPropagation(),
          },
            __('cite', {}, citing?.title ?? source.bookId)
          ),
          citing?.author && __('div', {className: 'muted'}, citing.author),
          snippet !== undefined && __('div', {className: 'cited-by-snippet'}, snippet),
        ),
        __(ChevronDown, {className: 'cited-by-toggle'}),
      ),
      !collapsed && __(SourcePage, {citation})
    )
  );
}

// The page the citation's footnote is on, with the footnote highlighted; fetched when it is first
// shown
function SourcePage({citation}: {citation: Citation}) {
  const result = useQuery(citationSourcePageQuery(citation.id));
  const text   = result.data?.sourcePageText;
  const html   = useMemo(
    () => (
      text === undefined
        ? ''
        : stripUnhighlightedBlocks(highlightFootnote(text, citation.source.footnoteIdentifier))
    ),
    [text, citation.source.footnoteIdentifier]
  );

  return match(result)
    .with({status: 'pending'}, () => __(LoadingSpinner, {}))
    .with({status: 'error'}, (r) => (
      __('p', {className: 'source-page error'}, "Couldn't load the citing page: ", r.error.message)
    ))
    .otherwise(() => (
      html.length === 0
        ? null
        : __(PageHtml, {className: 'source-page', html})
    ));
}

const BookNavigation = ({book, hrefForPage, pageId}: {
  book: Book,
  pageId: number,
  hrefForPage: (pageId: number, volume?: number) => string,
}) => {
  const [currentMode, setCurrentMode] = useState<'pages'|'contents'>('pages');

  const hasContents = book.contents.length > 0;

  return (
    __('div', {
      className: 'page-navigation' + (
        currentMode === 'contents' ? ' open-to-contents' : ' open-to-pager'
      ) + (
        hasContents ? ' has-contents' : ' without-contents'
      )
    },
      __('div', {className: 'page-navigation-controls'},
        book.contents.length > 0 && (
          __('button', {
            type:            'button',
            className:       'contents-button' + (currentMode === 'contents' ? ' open' : ''),
            title:           'Table of contents',
            'aria-label':    'Table of contents',
            'aria-expanded': currentMode === 'contents',
            onClick:         () => setCurrentMode(
              currentMode === 'contents' ? 'pages' : 'contents'
            ),
          }, __(ContentsIcon, {}))
        )
      ),

      __('div', {className: 'navigation-contents'},
        match(currentMode)
          .with('pages', () => (
            __(BookPager, {
              pages:          book.pageOrder,
              allPagesListed: book.allPagesListed,
              volume:         book.volume,
              volumes: book.volumes,
              hrefForPage,
            })
          ))
          .with('contents', () => (
            __(TableOfContents, {
              contents: book.contents,
              volumes:  book.volumes,
              volume:   book.volume,
              pageId,
              hrefForPage,
            })
          ))
          .exhaustive()
      )
    )
  );
};
