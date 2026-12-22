import { createElement as __, useCallback, useEffect, useMemo, useRef, useState } from 'react'
import './book_page.scss';
import { keepPreviousData, useQuery, type DefinedUseQueryResult, type UseQueryResult } from '@tanstack/react-query';
import { type Book, type BookPage, type ParallelText, type Citation, type CitingBook, type PageBlock, type JournalIssueSummary, type Note, type ReadingSection } from '../api';
import { citationSourcePageQuery, currentUserQuery, pageCitationsQuery, pageNotesQuery, pageWordsQuery, parallelWordsQuery, sectionPagesQuery } from '../queries';
import { match, P } from 'ts-pattern';
import BookPager from './book_pager';
import { Link, useNavigate } from 'react-router';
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
import {
  goToFootnote, isJumpingToFootnote, linkFootnotes, useFootnoteLinks, useFootnotePreview,
} from './footnote_links'
import { footnotesByPage } from '../core/footnote_links'
import { issueTitle, journalIssuePath, journalPath } from '../core/journals'
import { workPath } from '../core/works'
import {
  inSection, sectionLabel, sectionOfPage, storedReadingMode, storeReadingMode, type ReadingMode,
} from '../core/reading_sections'
import { sectionPages } from '../core/section_pages'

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

// A parallel text shown, alone or beside the book's
type ParallelShown = Exclude<ParallelView, {show: 'own'}>;

// Reading a book a page at a time or a section at a time (core/reading_sections.ts): the way
// the reader chose, kept in their browser for every book, and choosing the other
const useReadingMode = () => {
  const [mode, setMode] = useState<ReadingMode>(storedReadingMode);
  const choose          = (chosen: ReadingMode) => {
    setMode(chosen);
    storeReadingMode(chosen);
  };

  return [mode, choose] as const;
};

// The choice of reading a page at a time or a section at a time: the page read and the
// section it's in, by name ("Page 23", "Chapter 4"), the one read by in bold, the other a
// button that reads by it
function ReadingModeChoice({mode, choose, pageName, sectionName}: {
  mode:        ReadingMode,
  choose:      (mode: ReadingMode) => void,
  pageName:    string,
  sectionName: string,
}) {
  const choices = [
    {mode: 'pages' as const, label: pageName, title: 'Read a page at a time'},
    {mode: 'sections' as const, label: sectionName, title: 'Read a chapter or section at a time'},
  ];

  return (
    __('div', {className: 'reading-mode-choice', role: 'group', 'aria-label': 'Read by'},
      choices.map((c) => (
        mode === c.mode
          ? __('strong', {key: c.mode, 'aria-current': 'true'}, c.label)
          : __('button', {
            key:       c.mode,
            type:      'button',
            className: 'link-button',
            title:     c.title,
            onClick:   () => choose(c.mode),
          }, c.label)
      ))
    )
  );
}

// The index of the section read, of a book read by section: the one the page is read in
// (sectionOfPage), kept while the page changes within it as the reader scrolls (scrolledTo: the
// page scrolled to last), so the page it shares with the next doesn't turn it to the next
const useSectionRead = (sections: ReadingSection[], pageId: number, scrolledTo: React.RefObject<number | null>) => {
  const [read, setRead] = useState(() => ({pageId, index: sectionOfPage(sections, pageId)}));

  if (read.pageId === pageId) {
    return read.index;
  }
  else {
    const kept = scrolledTo.current === pageId && inSection(sections[read.index], pageId);
    const next = {pageId, index: kept ? read.index : sectionOfPage(sections, pageId)};
    setRead(next);
    return next.index;
  }
};

// The volume holding a page of the book, for its links (undefined for a book without volumes,
// whose links name none)
const volumeOfPage = (book: Book, pageId: number): number | undefined => (
  book.volumes.length === 0
    ? undefined
    : book.volumes.findLast((v) => v.firstPageId <= pageId && pageId <= v.lastPageId)?.volume ?? book.volume
);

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
  const navigate = useNavigate();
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
  const citingBooks  = useMemo(() => (
    new Map(citations?.foreignCitationTitles.map((b) => [b.bookId, b]) ?? [])
  ), [citations]);

  // read a section at a time, when the reader chose to and the book has sections (a Bible's
  // pages are its chapters already): the page is the one in view, the URL following it as the
  // reader scrolls (scrolledTo), so choosing pages again goes on from there
  const sections                  = book.isBible ? [] : book.sections ?? [];
  const [readingMode, chooseMode] = useReadingMode();
  const bySection                 = readingMode === 'sections' && sections.length > 0;
  const scrolledTo                = useRef<number | null>(null);
  const sectionIndex              = useSectionRead(sections, pageId, scrolledTo);
  const section                   = bySection ? sections[sectionIndex] : undefined;
  const hrefForAnyPage            = (id: number) => hrefForPage(id, volumeOfPage(book, id));
  const turnToPageInView          = useCallback((id: number) => {
    if (id !== scrolledTo.current) {
      scrolledTo.current = id;
      navigate(hrefForPage(id, volumeOfPage(book, id)), {replace: true});
    }
  }, [navigate, hrefForPage, book]);
  // the page asked for, when it isn't the one scrolled to: scrolled to once its section is shown
  const pageToShow                = scrolledTo.current === pageId ? null : pageId;

  const thisPageIndex = allPages.findIndex(p => p.pageId === pageId);
  const nextEntry     = thisPageIndex >= 0 ? allPages[thisPageIndex + 1] : undefined;
  const prevEntry     = thisPageIndex > 0 ? allPages[thisPageIndex - 1] : undefined;
  // past either end of the volume: the nearest page of the next or previous volume
  const nextVolume    = book.volumes.find((v) => v.volume === book.volume + 1);
  const prevVolume    = book.volumes.find((v) => v.volume === book.volume - 1);
  const nextSection   = section === undefined ? undefined : sections[sectionIndex + 1];
  const prevSection   = section === undefined ? undefined : sections[sectionIndex - 1];
  const nextPage      = match({entry: nextEntry, volume: nextVolume, section, nextSection})
    .with({section: P.nonNullable}, ({nextSection}) => nextSection && hrefForAnyPage(nextSection.firstPageId))
    .with({entry: P.nonNullable}, ({entry}) => hrefForPage(entry.pageId, volumeOf.get(entry.pageId)))
    .with({volume: P.nonNullable}, ({volume}) => hrefForPage(volume.firstPageId, volume.volume))
    .otherwise(() => undefined);
  const prevPage      = match({entry: prevEntry, volume: prevVolume, section, prevSection})
    .with({section: P.nonNullable}, ({prevSection}) => prevSection && hrefForAnyPage(prevSection.firstPageId))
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
  // reading by page or by section: under the links in the side column, else beside the choice
  // of languages; only when the page and its section both have names, and different ones
  const pageName          = pageNameOf(book, pageId);
  const sectionName       = sectionNameOf(sections[sectionIndex]);
  const readingModeChoice = pageName !== null && sectionName !== null && pageName !== sectionName
    && __(ReadingModeChoice, {
    mode:        bySection ? 'sections' : 'pages',
    // a page read alone, from its top
    choose:      (mode: ReadingMode) => {
      chooseMode(mode);
      if (mode === 'pages') {
        window.scrollTo({top: 0});
      }
    },
    pageName,
    sectionName,
  });
  // a parallel text shown, alone or beside the book's; null when the book's is shown alone
  const parallelShown = parallelView.show === 'own' ? null : parallelView;

  // a signed-in reader's notes on the page (the one in view, read by section): their quotes
  // marked on it, and listed above its citations (see page_notes.ts); the one pointed at, else
  // the one chosen, marked more strongly
  const signedIn                  = useQuery(currentUserQuery()).data?.user != null;
  const pageNotes                 = useQuery({
    ...pageNotesQuery(book.id, pageId), enabled: signedIn && (page !== null || bySection),
  }).data?.items ?? NO_NOTES;
  const [pointedNote, pointNote]  = useState<string | null>(null);
  const [chosenNote, chooseNote]  = useState<string | null>(null);
  const activeNote                = pointedNote ?? chosenNote;
  // the notes' quotes found on each page, by where: its text ("<pageId>"), or its footnotes
  // shown after its section's ("<pageId>:footnotes", see SectionFootnotes)
  const [ranges, setRanges]       = useState<Map<string, Map<string, Range>>>(() => new Map());
  const rangesOfPage              = useCallback((where: string, found: Map<string, Range>) => (
    setRanges((before) => (before.get(where) === found ? before : new Map(before).set(where, found)))
  ), []);
  const rangesOfThisPage          = useCallback((found: Map<string, Range>) => (
    page === null ? undefined : rangesOfPage(String(page.pageNumber), found)
  ), [page, rangesOfPage]);
  const noteRanges                = useMemo(() => new Map([
    ...(ranges.get(String(pageId)) ?? NO_RANGES), ...(ranges.get(`${pageId}:footnotes`) ?? NO_RANGES),
  ]), [ranges, pageId]);
  // a footnote shown beside its marker while the mouse is on it
  const footnotePreview           = useFootnotePreview();
  const choosePageNote            = useCallback((noteId: string) => {
    chooseNote(noteId);
    showNoteCard(noteId);
  }, []);

  const shown = match({bySection, error, page})
    .with({bySection: true}, () => (
      __(SectionText, {
        key: sectionIndex, book, section: section!, pageToShow, parallelShown, hrefForCitedBook,
        signedIn, activeNote, onChooseNote: choosePageNote, onRanges: rangesOfPage,
        onPageInView: turnToPageInView,
      })
    ))
    .with({error: P.string}, ({error}) => __('p', {className: "error"}, "Couldn't load this page: ", error))
    .with({page: null}, () => __(LoadingSpinner, {}))
    .otherwise(({page}) => (
      __(PageBody, {
        book, page: page!, parallelShown, hrefForCitedBook, notes: pageNotes, activeNote,
        onChooseNote: choosePageNote, onRanges: rangesOfThisPage,
        bible: {foreignCitations, citingBooks, hrefForCitingBook, showCitedBy, sourceSnippets: (
          (citations as { sourceSnippets?: Record<string, string> } | null)?.sourceSnippets ?? {}
        )},
      })
    ));

  return (
    __('div', {
      className:     'page-with-citations ' + (navigationOpen ? ' with-navigation' : ' without-navigation'),
      onPointerOver: footnotePreview.onPointerOver,
      onPointerOut:  footnotePreview.onPointerOut,
      onClick:       footnotePreview.hide,
    },
      footnotePreview.element,
      navigationOpen && __(BookNavigation, {book, hrefForPage, pageId, sections}),
      __('div', {className: 'full-page-layout' + (
        loading && !bySection ? ' loading' : ''
      ) + (
        book.isBible ? ' bible-page-layout' : ''
      ) + (
        bySection ? ' by-section' : ''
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
            section !== undefined
              ? __('div', {className: 'page-header-item section-title'}, sectionLabel(section))
              : headerBlocks.map((block, i) => (
                __('div', {key: i, className: 'page-header-item'},
                  __(PageHtml, {html: block.html}),
                )
              )),
            __('div', {className: 'spacer'}),
            __('div', {className: 'pager-buttons'},
              prevPage && (
                __(Link, {to: prevPage, title: section && prevSection && sectionLabel(prevSection)},
                  __('div', {className: 'pager-button'},
                    __(ChevronLeft, {}),
                    __('span', {}, 'previous'),
                  )
                )
              ),
              nextPage && (
                __(Link, {to: nextPage, title: section && nextSection && sectionLabel(nextSection)},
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
            __('div', {className: 'book-choices'},
              !sideColumn && readingModeChoice,
              book.parallelTexts.length > 0 && !book.isBible && __(ParallelChoice, {
                book, view: parallelView, choose: chooseParallelView,
              }),
            ),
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
        shown,
      ),
      // its contents kept in view while a long section scrolls past (book_page.scss)
      sideColumn && __('aside', {className: 'cited-by'}, __('div', {className: 'cited-by-content'},
        bookLinks,
        readingModeChoice,
        pageNotes.length > 0 && __(PageNotes, {
          notes:    pageNotes,
          ranges:   noteRanges,
          activeId: activeNote,
          bookTitle: book.title,
          onPoint:  pointNote,
          onChoose: chooseNote,
        }),
        __('h2', {}, bySection ? `Cited by: ${ pageLabelOf(book, pageId) }` : 'Cited by'),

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
      ))
    )
  );
};

const NO_RANGES = new Map<string, Range>();

// A page as the reader knows it: its printed number ("p. 12", "p. xii"), or what's printed in
// its place ("Book II, Chapter 15"), else its place in the scan
const printedPageLabel = (printed: string, pageId: number): string => {
  if (/^([0-9]+|[ivxlcdm]+)$/i.test(printed)) {
    return 'p. ' + printed;
  }
  else if (printed.length > 0) {
    return printed;
  }
  else {
    return 'scan ' + pageId;
  }
};

const pageLabelOf = (book: Book, pageId: number): string => printedPageLabel(
  book.pageOrder.find((p) => p.pageId === pageId && !p.isVolume)?.printedPageNumber ?? '', pageId,
);

// A page by name, to read it by: "Page 12", "Page xii", or what's printed in its place
// ("Book II, Chapter 15"); null when nothing is printed
const pageNameOf = (book: Book, pageId: number): string | null => {
  const printed = book.pageOrder.find((p) => p.pageId === pageId && !p.isVolume)?.printedPageNumber ?? '';

  if (/^([0-9]+|[ivxlcdm]+)$/i.test(printed)) {
    return 'Page ' + printed;
  }
  else if (printed.length > 0) {
    return printed;
  }
  else {
    return null;
  }
};

// A section by name, to read by it ("Chapter 4", "Chapter 3 (2 of 4)"); null for none, or one
// without a title
const sectionNameOf = (section: ReadingSection | undefined): string | null => (
  section === undefined || section.title.length === 0 ? null : sectionLabel(section)
);

// A page's text: its blocks (its running heads aside, and read by section its footers too, and
// its footnotes, shown after the section's text: see SectionFootnotes),
// or a parallel text's beside them or in their place. Text selected on it can be kept as a note
// (see note_selection.ts); the reader's notes' quotes are marked in it, found reported by
// onRanges, and a click on one chooses its note (onChooseNote). bible: what a Bible's page shows
// beside its verses (see BiblePage).
function PageBody({
  book, page, parallelShown, hrefForCitedBook, notes, activeNote, onChooseNote, onRanges,
  bySection = false, bible,
}: {
  book: Book,
  page: BookPage,
  parallelShown: ParallelShown | null,
  hrefForCitedBook: (bookId: string, pageId: number | null) => string,
  notes: Note[],
  activeNote: string | null,
  onChooseNote: (noteId: string) => void,
  onRanges: (ranges: Map<string, Range>) => void,
  bySection?: boolean,
  bible?: {
    foreignCitations: Citation[],
    citingBooks: Map<string, CitingBook>,
    hrefForCitingBook: (bookId: string, pageId: number) => string,
    showCitedBy: boolean,
    sourceSnippets: Record<string, string>,
  },
}) {
  const pageId    = page.pageNumber;
  // Latin to look up, its words asked for beside the page and the parallel text themselves: the
  // book's own text, and a parallel text shown, when they're Latin (see latin_words.ts)
  const latinPage     = book.language === 'la' && !book.isBible;
  const latinParallel = parallelShown !== null && parallelShown.text.language === 'la' && !book.isBible;
  const pageWords     = useQuery({...pageWordsQuery(book.id, pageId), enabled: latinPage});
  const parallelWords = useQuery({
    ...parallelWordsQuery(book.id, parallelShown?.text.id ?? '', pageId), enabled: latinParallel,
  });

  const pageText   = useRef<HTMLDivElement>(null);
  const noteRanges = useNoteRanges(pageText, notes, activeNote);
  useEffect(() => onRanges(noteRanges), [noteRanges, onRanges]);
  // a footnote's marker going to the footnote, and its number back (see footnote_links.ts)
  const goToFootnote = useFootnoteLinks(pageText, page);
  // read by section, its markers are linked with its footnotes after the section (SectionText)
  // a click on a quote marked (not one ending a selection) chooses its note
  const clickPageText = (e: React.MouseEvent) => {
    const id = window.getSelection()?.isCollapsed === false ? null : noteAt(noteRanges, e.clientX, e.clientY);
    if (goToFootnote(e)) {
      return;
    }
    else if (id !== null) {
      onChooseNote(id);
    }
  };

  const hidden     = bySection ? ['PageHeader', 'PageFooter', 'Footnote'] : ['PageHeader'];
  const bodyBlocks = page.blocks.filter((block) => !hidden.includes(block.label));

  return (
    __('div', {className: 'page-text', ref: pageText, onClick: clickPageText, onKeyDown: goToFootnote},
      __(NoteSelection, {
        bookId: book.id, pageNumber: page.pageNumber, bookTitle: book.title, printedPageNumber: page.printedPageNumber,
      },
        match({isBible: book.isBible && bible !== undefined, empty: page.blocks.length === 0})
          .with({empty: true}, () => (
            __('article', {className: 'page'},
              __('p', {className: 'muted'}, 'No text on this page.')
            )
          ))
          .with({isBible: true}, () => (
            // a new page starts with no verse's citations listed
            __(BiblePage, {key: page.pageNumber, book, page, ...bible!})
          ))
          .with({isBible: false}, () => parallelShown !== null, () => (
            __(LatinWords, {sources: {page: latinPage ? pageWords : null, parallel: latinParallel ? parallelWords : null}},
              __(ParallelPageView, {
                bookId:      book.id,
                page,
                text:        parallelShown!.text,
                alone:       parallelShown!.show === 'parallel',
                renderBlock: (block: PageBlock, key: number) => (
                  hidden.includes(block.label) && block.label !== 'PageHeader'
                    ? null
                    : __(Block, {key, block, hrefForCitedBook, latin: latinPage})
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
      )
    )
  );
}

// The part of the band across the window (from its top) a page is in view in: the first page
// with some of it there is the one in view
const IN_VIEW_MARGIN = '-20% 0px -60% 0px';

// A reading section's pages one after another, each marked with its number where it starts, their
// running heads and footers left out, and then their footnotes, by page (SectionFootnotes), each
// page's markers linked with its footnotes there (see footnote_links.ts). The page in view is
// reported as the reader scrolls (onPageInView); pageToShow, a page of the section asked for, is
// scrolled to once the pages are there (the first, to the section's top, when it's above the
// window).
function SectionText({
  book, section, pageToShow, parallelShown, hrefForCitedBook, signedIn, activeNote, onChooseNote,
  onRanges, onPageInView,
}: {
  book: Book,
  section: ReadingSection,
  pageToShow: number | null,
  parallelShown: ParallelShown | null,
  hrefForCitedBook: (bookId: string, pageId: number | null) => string,
  signedIn: boolean,
  activeNote: string | null,
  onChooseNote: (noteId: string) => void,
  onRanges: (where: string, ranges: Map<string, Range>) => void,
  onPageInView: (pageId: number) => void,
}) {
  const result    = useQuery(sectionPagesQuery(book.id, section.firstPageId, section.lastPageId));
  // only the section's own part of a page it shares with the one before or after it
  const pages     = useMemo(() => (
    result.data === undefined ? null : sectionPages(result.data, section)
  ), [result.data, section]);
  const footnotes = useMemo(() => footnotesByPage(pages ?? []), [pages]);
  const container = useRef<HTMLDivElement>(null);

  useEffect(() => {
    const el = container.current;
    if (el === null || pages === null) {
      return;
    }
    else {
      const unlink = pages.flatMap((p) => {
        const text  = el.querySelector(`.section-page[data-page-id="${p.pageNumber}"]`);
        const notes = el.querySelector(`.section-footnotes-page[data-footnotes-of="${p.pageNumber}"]`);
        return text === null || notes === null ? [] : [linkFootnotes(text, notes)];
      });
      return () => unlink.forEach((u) => u());
    }
  }, [pages]);
  const inView    = useRef(onPageInView);
  inView.current  = onPageInView;

  useEffect(() => {
    const el = container.current;
    if (el === null || pages === null || pageToShow === null) {
      return;
    }
    else if (pageToShow === section.firstPageId) {
      if (el.getBoundingClientRect().top < 0) {
        window.scrollTo({top: 0});
      }
    }
    else {
      el.querySelector(`[data-page-id="${pageToShow}"]`)?.scrollIntoView({block: 'start'});
    }
  }, [pages, pageToShow, section.firstPageId]);

  useEffect(() => {
    const el = container.current;
    if (el === null || pages === null) {
      return;
    }
    else {
      const visible  = new Set<number>();
      // reading the footnotes after the text, or going to one or back, the page stays the one
      // read last (or whose marker was clicked)
      let inNotes    = false;
      const observer = new IntersectionObserver((entries) => {
        for (const entry of entries) {
          const target = entry.target as HTMLElement;
          if (target.classList.contains('section-footnotes')) {
            inNotes = entry.isIntersecting;
          }
          else if (entry.isIntersecting) {
            visible.add(Number(target.dataset.pageId));
          }
          else {
            visible.delete(Number(target.dataset.pageId));
          }
        }
        const first = pages.find((p) => visible.has(p.pageNumber));
        if (first !== undefined && !inNotes && !isJumpingToFootnote()) {
          inView.current(first.pageNumber);
        }
      }, {rootMargin: IN_VIEW_MARGIN});

      el.querySelectorAll('[data-page-id], .section-footnotes').forEach((page) => observer.observe(page));
      return () => observer.disconnect();
    }
  }, [pages]);

  return match(result)
    .with({status: 'error'}, (r) => __('p', {className: 'error'}, "Couldn't load this section: ", r.error.message))
    .with({status: 'pending'}, () => __(LoadingSpinner, {}))
    .otherwise(() => (
      __('div', {className: 'section-text', ref: container},
        (pages ?? []).map((page) => (
          __(SectionPage, {
            key: page.pageNumber, book, page, parallelShown, hrefForCitedBook, signedIn, activeNote,
            onChooseNote, onRanges,
          })
        )),
        footnotes.length > 0 && __('section', {className: 'section-footnotes', 'aria-label': 'Notes'},
          __('h2', {}, 'Notes'),
          footnotes.map(({page, blocks}) => (
            __(SectionFootnotes, {
              key: page.pageNumber, book, page, blocks, hrefForCitedBook, signedIn, activeNote,
              onChooseNote, onRanges,
            })
          ))
        )
      )
    ));
}

// A page's footnotes, shown after its section's text under its number: as they'd be under the
// page, its words looked up when it's Latin, its notes' quotes marked in it and text selected in
// it kept as a note of the page (see PageBody)
function SectionFootnotes({
  book, page, blocks, hrefForCitedBook, signedIn, activeNote, onChooseNote, onRanges,
}: {
  book: Book,
  page: BookPage,
  blocks: PageBlock[],
  hrefForCitedBook: (bookId: string, pageId: number | null) => string,
  signedIn: boolean,
  activeNote: string | null,
  onChooseNote: (noteId: string) => void,
  onRanges: (where: string, ranges: Map<string, Range>) => void,
}) {
  const latin      = book.language === 'la' && !book.isBible;
  const words      = useQuery({...pageWordsQuery(book.id, page.pageNumber), enabled: latin});
  const notes      = useQuery({...pageNotesQuery(book.id, page.pageNumber), enabled: signedIn}).data?.items ?? NO_NOTES;
  const element    = useRef<HTMLDivElement>(null);
  const noteRanges = useNoteRanges(element, notes, activeNote);
  useEffect(() => onRanges(`${page.pageNumber}:footnotes`, noteRanges), [noteRanges, onRanges, page.pageNumber]);
  const click      = (e: React.MouseEvent) => {
    const id = window.getSelection()?.isCollapsed === false ? null : noteAt(noteRanges, e.clientX, e.clientY);
    if (goToFootnote(e)) {
      return;
    }
    else if (id !== null) {
      onChooseNote(id);
    }
  };

  return (
    __('div', {
      className:          'section-footnotes-page',
      'data-footnotes-of': page.pageNumber,
      ref:                element,
      onClick:            click,
      onKeyDown:          goToFootnote,
    },
      __('div', {className: 'section-page-number'}, printedPageLabel(page.printedPageNumber, page.pageNumber)),
      __(NoteSelection, {
        bookId: book.id, pageNumber: page.pageNumber, bookTitle: book.title, printedPageNumber: page.printedPageNumber,
      },
        __(LatinWords, {sources: {page: latin ? words : null, parallel: null}},
          // styled as they are under the page (book_view.scss)
          __('div', {className: 'page'},
            blocks.map((block, i) => __(Block, {key: i, block, hrefForCitedBook, latin}))
          )
        )
      )
    )
  );
}

// A page of a section: its number, then its text (see PageBody), its notes asked for by itself
function SectionPage({
  book, page, parallelShown, hrefForCitedBook, signedIn, activeNote, onChooseNote, onRanges,
}: {
  book: Book,
  page: BookPage,
  parallelShown: ParallelShown | null,
  hrefForCitedBook: (bookId: string, pageId: number | null) => string,
  signedIn: boolean,
  activeNote: string | null,
  onChooseNote: (noteId: string) => void,
  onRanges: (where: string, ranges: Map<string, Range>) => void,
}) {
  const notes      = useQuery({...pageNotesQuery(book.id, page.pageNumber), enabled: signedIn}).data?.items ?? NO_NOTES;
  const pageRanges = useCallback((found: Map<string, Range>) => onRanges(String(page.pageNumber), found), [onRanges, page.pageNumber]);

  return (
    __('div', {className: 'section-page', 'data-page-id': page.pageNumber},
      __('div', {className: 'section-page-number'}, printedPageLabel(page.printedPageNumber, page.pageNumber)),
      __(PageBody, {
        book, page, parallelShown, hrefForCitedBook, notes, activeNote, onChooseNote,
        onRanges: pageRanges, bySection: true,
      })
    )
  );
}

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

// The pager, or the table of contents: the book's contents, else (for a book with none) its
// reading sections
const BookNavigation = ({book, hrefForPage, pageId, sections}: {
  book: Book,
  pageId: number,
  hrefForPage: (pageId: number, volume?: number) => string,
  sections: ReadingSection[],
}) => {
  const [currentMode, setCurrentMode] = useState<'pages'|'contents'>('pages');

  const hasContents = book.contents.length > 0 || sections.length > 0;

  return (
    __('div', {
      className: 'page-navigation' + (
        currentMode === 'contents' ? ' open-to-contents' : ' open-to-pager'
      ) + (
        hasContents ? ' has-contents' : ' without-contents'
      )
    },
      __('div', {className: 'page-navigation-controls'},
        hasContents && (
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
            book.contents.length > 0
              ? __(TableOfContents, {
                contents: book.contents,
                volumes:  book.volumes,
                volume:   book.volume,
                pageId,
                hrefForPage,
              })
              : __(SectionList, {book, sections, pageId, hrefForPage})
          ))
          .exhaustive()
      )
    )
  );
};

// A book's reading sections as its table of contents, for a book with no contents: each with
// its first page's number, the one the page is read in marked
function SectionList({book, sections, pageId, hrefForPage}: {
  book: Book,
  sections: ReadingSection[],
  pageId: number,
  hrefForPage: (pageId: number, volume?: number) => string,
}) {
  const current = sectionOfPage(sections, pageId);

  // as the table of contents is (table_of_contents.scss)
  return (
    __('nav', {className: 'table-of-contents section-list', 'aria-label': 'Sections'},
      __('ul', {className: 'contents-list'},
        sections.map((s, i) => (
          __('li', {key: i, className: 'contents-entry' + (i === current ? ' current' : '')},
            __('div', {className: 'contents-row'},
              __('span', {className: 'contents-toggle-space'}),
              __(Link, {className: 'contents-link', to: hrefForPage(s.firstPageId, volumeOfPage(book, s.firstPageId))},
                __('span', {}, sectionLabel(s)),
                __('span', {className: 'contents-page'}, pageLabelOf(book, s.firstPageId)),
              )
            )
          )
        ))
      )
    )
  );
}
