import { Inject, Injectable } from '@nestjs/common';
import type { Kysely } from 'kysely';
import { DB } from './database.module';
import type { Database } from './database';
import { citation_columns, to_citation_dto, type CitationDto } from './citations.service';
import { PageCitationQueries } from '../model/page_citations';
import { CitedPageQueries } from '../model/cited_pages';
import type { ContentsEntry } from '../core/contents';
import type { ReadingSection } from '../core/reading_sections';
import {
  pageOrderOf, selectVolume, volumeName, type PageOrderEntry,
} from '../core/volumes';
import type { LabelledVolume } from '../core/book_layout.ts';
import { BookLayoutQueries } from '../model/book_layouts.ts';
import { AlternateIdsQueries } from '../model/alternate_ids';
import { CopyrightStatusCheckScopes } from '../model/copyright_status_checks';
import { assertNotWithheld } from './copyright';
import { makeSourceSnippets, saveSourceSnippets } from '../model/citation_source_pages';
import {
  PageCitedCountsCacheActions, PageCitedCountsCacheQueries,
} from '../model/page_cited_counts_cache';
import { isBible } from '../core/bible';
import { BookScopes, BookSelectors } from '../model/books.js';
import { BookCitedCountsCacheActions, BookCitedCountsCacheSql } from '../model/book_cited_counts_cache.ts';
import { PageCitationsCacheActions, PageCitationsCacheQueries } from '../model/page_citations_cache.ts';
import { BookOverviewQueries } from '../model/book_overview.js';
import { ParallelTextQueries, type ParallelTextRow } from '../model/parallel_texts.ts';
import { JournalQueries } from '../model/journals.ts';
import { CollectionQueries } from '../model/collections.ts';
import { toIssue, type JournalIssueSummary } from './journals.service';
import { DbScopes, withScopes } from '../model/model_utils.js';

export type BookSummary = { id: string, title: string, author: string, url?: string, coverPhotoPath?: string, pageCount: number, citedByCount: number };
// A page as pageOrder lists it (see core/volumes.ts): citedByCount is null in GET /books/{bookId}'s
// placeholder, counted in GET /books/{bookId}/pageOrder
export type { PageOrderEntry };

// GET /books/{bookId}/pageOrder: the volume opened, and its pageOrder with citations counted
export type PageOrderForApi = {
  volume: number,
  pageOrder: PageOrderEntry[],
  allPagesListed: boolean,
};
// One of a book's volumes (see core/volumes.ts), without its pages. label: its proper name
// ("Isaias", "Prima Pars"; book_part_names), when it has one.
export type VolumeSummary = {
  volume: number,
  partType: string,
  partValue: string,
  firstPageId: number,
  lastPageId: number,
  pageCount: number,
  label?: string,
};
// isBible: a translation of the Bible (alternate id 'bible'), its pages a chapter each, its
// verses a paragraph each
// A text shown beside the book's own (the ParallelText schema in api.yaml)
export type ParallelTextForApi = {
  id: string, language: string, relation: 'original' | 'translation' | 'version',
  title: string | null, translator: string | null, source: string, edition: string | null,
  url: string | null, license: string | null, attribution: string | null,
};

// GET /books/{bookId}/pages/{pageId}/parallel/{parallelTextId}: a parallel
// text's blocks on a page, each beside the page's blocks fromPosition to
// toPosition (their places among the page's blocks, from 0), both null for one
// matched to the page as a whole
export type ParallelPageForApi = {
  parallelText: ParallelTextForApi,
  pageNumber: number,
  blocks: { html: string, fromPosition: number | null, toPosition: number | null }[],
};

const parallelTextOf = (t: ParallelTextRow): ParallelTextForApi => ({
  id:          t.id,
  language:    t.language,
  relation:    t.relation,
  title:       t.title,
  translator:  t.translator,
  source:      t.source,
  edition:     t.edition,
  url:         t.url,
  license:     t.license,
  attribution: t.attribution,
});

export type BookForApi = BookSummary & {
  isBible: boolean,
  // its authors as the authors table has them, for links to their pages
  authors: { id: string, name: string }[],
  // the language of the book's own text ('en', 'la'); null when not known
  language: string | null,
  // the texts that can be shown beside it
  parallelTexts: ParallelTextForApi[],
  // the journal issue it's an article in; null for a book
  journalIssue: JournalIssueSummary | null,
  // the collection it's printed in, and its volumes there; null for none
  collection: { name: string, firstVolume: number, lastVolume: number } | null,
  // pageOrder lists every page of the book, not only the open volume's
  allPagesListed: boolean,
  volume: number,
  volumes: VolumeSummary[],
  pageOrder: PageOrderEntry[],
  contents: ContentsEntry[],
  // its reading sections, read a section at a time (core/reading_sections.ts);
  // empty for a book read a page at a time only
  sections: ReadingSection[],
};

// GET /books/{bookId}/pages/{pageId}: a page's blocks, each with the citations in it (its
// footnotes'); the citations of the page in other books are GET .../citations (PageCitationsForApi)
export type BookPageForApi = {
  bookId: string,
  pageNumber: number,
  printedPageNumber: string,
  // position: the block's place on the page (page_blocks.position), from 0
  blocks: { label: string, position: number, html: string, citations: FootnoteCitationDto[] }[],
};

// A citation in a page's footnotes, with the book it points at and the page of
// it cited (see model/cited_pages.ts): null when it points at no book shown
export type FootnoteCitationDto = CitationDto & {
  cited: { bookId: string, pageId: number | null } | null,
};

// GET /books/{bookId}/pages/{pageId}/citations: the citations in other books that point at the
// page, the title and author of each book one is in, and for each citation the words of the citing
// book around its footnote's marker (by citation id; see footnoteContext)
export type PageCitationsForApi = {
  bookId: string,
  pageNumber: number,
  foreignCitations: CitationDto[],
  foreignCitationTitles: { bookId: string, title: string, author: string }[],
  sourceSnippets: Record<string, string>,
};

@Injectable()
export class BooksService {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {}

  // GET /books/{bookId}/overview: what the book's own page shows besides its
  // text: its authors and categories, the books citing it most and those it
  // cites most, and the most cited in its subjects; undefined for no such book
  async overview(bookId: string, length: number) {
    // all at once, the database being a round trip away: each is empty for a book not there
    const [book, withheld, authors, categories, citedBy, cites, related] = await Promise.all([
      this.db.selectFrom('books').select(['id', 'translator']).where('id', '=', bookId).executeTakeFirst(),
      assertNotWithheld(this.db, bookId).then(() => null, (e: unknown) => e),
      BookOverviewQueries.findAuthors(this.db, bookId),
      BookOverviewQueries.findCategories(this.db, bookId),
      BookOverviewQueries.findCitingBooks(this.db, bookId, length),
      BookOverviewQueries.findCitedBooks(this.db, bookId, length),
      BookOverviewQueries.findRelatedBooks(this.db, bookId, length),
    ]);

    if (book === undefined) {
      return undefined;
    }
    else if (withheld !== null) {
      throw withheld;
    }
    else {
      return { translator: book.translator ?? null, authors, categories, citedBy, cites, related };
    }
  }

  // The books other books cite most, the most first (language: only books in
  // it); those likely under copyright left out
  async mostCited(opts: { length: number, language?: string | undefined }): Promise<BookSummary[]> {
    await BookCitedCountsCacheActions.fillCachedCounts(this.db);
    const rows = await withScopes(
      this.db.selectFrom('books'), [
        BookScopes.inLanguage(opts.language),
        CopyrightStatusCheckScopes.shownInSearches(),
      ])
      .select(['books.id', 'books.title', 'books.author', 'books.url', 'books.cover_photo_path', BookSelectors.pageCount])
      .innerJoin(BookCitedCountsCacheSql.cachedCountsSql().as('cited'), (join) => join.onRef('cited.book_id', '=', 'books.id'))
      .select('cited.n')
      .orderBy('cited.n', 'desc')
      .orderBy('books.title')
      .limit(opts.length)
      .execute();

    return rows.map((r) => ({
      id:             r.id,
      title:          r.title,
      author:         r.author,
      url:            r.url ?? null,
      coverPhotoPath: r.cover_photo_path ?? null,
      pageCount:      Number(r.page_count ?? 0),
      citedByCount:   Number(r.n),
    }));
  }

  // authorId: only that author's books. journalIssueId: only that journal issue's articles, in
  // the order they're printed. language: only books in it ('la'). Books likely under copyright
  // are left out (see shownInSearches in core/copyright_status.ts).
  async search(opts: {
    offset: number,
    length: number,
    query?: string | undefined,
    authorId?: string | undefined,
    journalIssueId?: string | undefined,
    language?: string | undefined,
    // only books in every one of these categories
    categoryIds?: string[] | undefined }
  ): Promise<{ items: BookSummary[], count: number }> {
    // both at once, the database being a round trip away
    const [rows, total] = await Promise.all([
      withScopes(
        this.db.selectFrom('books'), [
          BookScopes.scopedToQuery(opts.query),
          BookScopes.byAuthor(opts.authorId),
          BookScopes.inJournalIssue(opts.journalIssueId),
          BookScopes.inLanguage(opts.language),
          BookScopes.inCategories(opts.categoryIds),
          CopyrightStatusCheckScopes.shownInSearches(),
          DbScopes.offsetAndLimitScope(opts.offset, opts.length),
          ...(opts.journalIssueId === undefined ? [] : [BookScopes.sortedByJournalPage()]),
          BookScopes.sortedForDisplay()
        ])
        .select((eb) => [
          'books.id',
          'books.title',
          'books.author',
          'books.url',
          'books.cover_photo_path',
          BookSelectors.pageCount,
          BookSelectors.citedByCount(eb),
        ])
        .execute(),
      withScopes(
        this.db.selectFrom('books'), [
          BookScopes.scopedToQuery(opts.query),
          BookScopes.byAuthor(opts.authorId),
          BookScopes.inJournalIssue(opts.journalIssueId),
          BookScopes.inLanguage(opts.language),
          BookScopes.inCategories(opts.categoryIds),
          CopyrightStatusCheckScopes.shownInSearches(),
        ])
        .select((eb) => eb.fn.countAll<string>().as('count'))
        .executeTakeFirstOrThrow(),
    ]);

    return {
      items: rows.map((r) => ({
        id:             r.id,
        title:          r.title,
        author:         r.author,
        url:            r.url ?? null,
        coverPhotoPath: r.cover_photo_path ?? null,
        pageCount:      Number(r.page_count ?? 0),
        citedByCount:   Number(r.cited_by_count ?? 0),
      })),
      count: Number(total.count),
    };
  }

  // A book opened to one of its volumes: `volume`, else the first holding `pageId`, else volume 1
  // (see core/volumes.ts). pageOrder holds only that volume's pages, or every volume's, with a
  // marker where each starts (a short book) or without (short volumes; see pageOrderLayout); it's
  // a placeholder, its citedByCounts null, for getPageOrder to replace (counting citations is
  // slow). contents is the whole book's. null when there is no such book or volume.
  async get(
    bookId: string, opts: { volume?: number | undefined, pageId?: number | undefined } = {}
  ): Promise<BookForApi | null> {
    // all at once, the database being a round trip away: each is empty for a book not there
    const [, book, layout, texts, issue, placed, authors, alternateIds] = await Promise.all([
      assertNotWithheld(this.db, bookId),
      this.db
        .selectFrom('books')
        .select((eb) => [
          'books.id', 'books.title', 'books.author', 'books.url', 'books.cover_photo_path',
          'books.language', BookSelectors.citedByCount(eb),
        ])
        .where('books.id', '=', bookId)
        .executeTakeFirst(),
      this.layoutOf(bookId, opts),
      ParallelTextQueries.findParallelTexts(this.db, bookId),
      JournalQueries.findIssueOfBook(this.db, bookId),
      CollectionQueries.findCollectionOfBook(this.db, bookId),
      BookOverviewQueries.findAuthors(this.db, bookId),
      AlternateIdsQueries.findAlternateIds(this.db, bookId),
    ]);

    if (!book || layout === null) {
      return null;
    }
    else {
      const { pages, contents, sections, volumes, volume, labelOf } = layout;
      // the placeholder: counting each page's citations is left to GET /books/{bookId}/pageOrder
      const { pageOrder, allPagesListed } = pageOrderOf({
        pages, volumes, volume, citedBy: null, markerName: (v) => labelOf(v) ?? volumeName(v),
      });

      return {
        id:            book.id,
        title:         book.title,
        author:        book.author,
        ...(book.url ? { url: book.url } : {}),
        ...(book.cover_photo_path ? { coverPhotoPath: book.cover_photo_path } : {}),
        pageCount:     pages.length,
        citedByCount:  Number(book.cited_by_count ?? 0),
        isBible:       isBible(alternateIds),
        authors,
        language:      book.language,
        parallelTexts: texts.map(parallelTextOf),
        journalIssue:  issue === undefined ? null : toIssue(issue),
        collection:    placed ?? null,
        volume,
        volumes:       volumes.map((v): VolumeSummary => {
          const label = labelOf(v);
          return {
            volume:      v.number,
            partType:    v.partType,
            partValue:   String(v.partValue),
            firstPageId: v.pageIds[0]!,
            lastPageId:  v.pageIds[v.pageIds.length - 1]!,
            pageCount:   v.pageIds.length,
            ...(label === undefined ? {} : { label }),
          };
        }),
        pageOrder,
        allPagesListed,
        // the whole book's, every volume's entries: those of other volumes go to their pages
        // in those volumes
        contents,
        sections,
      };
    }
  }

  // A parallel text's blocks on a page of the book; null when the book has no
  // such parallel text
  async getParallelPage(
    bookId: string, parallelTextId: string, pageNumber: number,
  ): Promise<ParallelPageForApi | null> {
    await assertNotWithheld(this.db, bookId);

    const text = await ParallelTextQueries.findParallelText(this.db, bookId, parallelTextId);

    if (text === undefined) {
      return null;
    }
    else {
      const blocks = await ParallelTextQueries.findParallelBlocks(this.db, text.id, pageNumber);
      return {
        parallelText: parallelTextOf(text),
        pageNumber,
        blocks:       blocks.map((b) => ({
          html: b.html, fromPosition: b.from_position, toPosition: b.to_position,
        })),
      };
    }
  }

  // A book's pageOrder as GET /books/{bookId} lists it (opened the same way), with each page's
  // citations counted: by printed page number, or by the parts of one of the page's
  // book_pages_to_citations rows (as getPage finds them). null when there's no such book or
  // volume.
  async getPageOrder(
    bookId: string, opts: { volume?: number | undefined, pageId?: number | undefined } = {}
  ): Promise<PageOrderForApi | null> {
    await assertNotWithheld(this.db, bookId);

    const book   = await this.db.selectFrom('books').select('books.id')
      .where('books.id', '=', bookId)
      .executeTakeFirst();
    const layout = book ? await this.layoutOf(bookId, opts) : null;

    if (layout === null) {
      return null;
    }
    else {
      const { pages, volumes, volume, labelOf } = layout;
      const citedBy                             = await this.citedCounts(bookId);

      return {
        volume,
        ...pageOrderOf({
          pages, volumes, volume, citedBy, markerName: (v) => labelOf(v) ?? volumeName(v),
        }),
      };
    }
  }

  // The citations of each of a book's pages counted (citedCountsByPage): cached, else counted and
  // then cached (page_cited_counts_cache, cleared when what's counted changes)
  private async citedCounts(bookId: string): Promise<Map<number, number>> {
    const cached = await PageCitedCountsCacheQueries.findCachedCounts(this.db, bookId);

    if (cached !== null) {
      return cached;
    }
    else {
      const counts = await PageCitationQueries.citedCountsByPage(this.db, bookId);
      await PageCitedCountsCacheActions.saveCachedCounts(this.db, bookId, counts);
      return counts;
    }
  }

  // How a book is laid out: its pages, its volumes, table of contents and reading sections (stored, see
  // model/book_layouts.ts), the volume to open (see selectVolume), and a volume's proper name
  // (book_part_names: "Isaias", "Prima Pars"). null when it has no such volume.
  private async layoutOf(
    bookId: string, opts: { volume?: number | undefined, pageId?: number | undefined }
  ) {
    const [pages, { volumes, contents, sections }] = await Promise.all([
      this.db
        .selectFrom('pages')
        .select(['pages.page_number', 'pages.printed_page_number'])
        .where('pages.book_id', '=', bookId)
        .orderBy('pages.page_number')
        .execute(),
      BookLayoutQueries.findOrSaveLayout(this.db, bookId),
    ]);
    const volume                                   = selectVolume(volumes, opts);
    const labelOf                                  = (v: LabelledVolume) => v.label;

    return volume === null ? null : { pages, contents, sections, volumes, volume, labelOf };
  }

  // One page of a book: its blocks with the citations in their footnotes (the citations of it in
  // other books are getPageCitations'). null when there is no such page.
  async getPage(bookId: string, pageNumber: number): Promise<BookPageForApi | null> {
    return (await this.getPages(bookId, pageNumber, pageNumber))[0] ?? null;
  }

  // A book's pages `from` to `to` (by page number, both in), as getPage has each: those there,
  // in page order (none for no such book)
  async getPages(bookId: string, from: number, to: number): Promise<BookPageForApi[]> {
    // all at once, the database being a round trip away; the cited pages after
    const [, pages, blocks, blockCitations] = await Promise.all([
      assertNotWithheld(this.db, bookId),
      this.db
        .selectFrom('pages')
        .select(['pages.page_number', 'pages.printed_page_number'])
        .where('pages.book_id', '=', bookId)
        .where('pages.page_number', '>=', from)
        .where('pages.page_number', '<=', to)
        .orderBy('pages.page_number')
        .execute(),
      this.db
        .selectFrom('page_blocks')
        .select(['page_blocks.id', 'page_blocks.page_number', 'page_blocks.label', 'page_blocks.position', 'page_blocks.html'])
        .where('page_blocks.book_id', '=', bookId)
        .where('page_blocks.page_number', '>=', from)
        .where('page_blocks.page_number', '<=', to)
        .orderBy('page_blocks.page_number')
        .orderBy('page_blocks.position')
        .execute(),
      this.db
        .selectFrom('citations')
        .select((eb) => [...citation_columns(eb), 'citations.page_block_id'])
        .where('citations.page_block_id', 'in', (eb) => eb.selectFrom('page_blocks')
          .select('page_blocks.id')
          .where('page_blocks.book_id', '=', bookId)
          .where('page_blocks.page_number', '>=', from)
          .where('page_blocks.page_number', '<=', to))
        .orderBy('citations.id')
        .execute(),
    ]);

    const cited = pages.length === 0 ? new Map() : new Map((await CitedPageQueries.findCitedPages(
      this.db, blockCitations.map((c) => c.id),
    )).map((c) => [c.citationId, { bookId: c.bookId, pageId: c.pageId }]));

    return pages.map((page) => ({
      bookId,
      pageNumber:        page.page_number,
      printedPageNumber: page.printed_page_number,
      blocks:            blocks.filter((b) => b.page_number === page.page_number).map((b) => ({
        label:     b.label,
        position:  b.position,
        html:      b.html,
        citations: blockCitations
          .filter((c) => c.page_block_id === b.id)
          .map((c) => ({ ...to_citation_dto(c), cited: cited.get(c.id) ?? null })),
      })),
    }));
  }

  // The citations in other books that point at a page of a book: by its printed page number (when
  // that's a number; roman numerals and unnumbered pages can't be cited by number), or by the
  // parts of one of its book_pages_to_citations rows; and those books' titles and authors. The
  // text of the page each citing footnote is on is fetched separately, when it is shown
  // (GET /citations/{citationId}/sourcePage). null when there is no such page. Cached a page at
  // a time (model/page_citations_cache.ts): the Bible's most cited pages have thousands.
  async getPageCitations(bookId: string, pageNumber: number): Promise<PageCitationsForApi | null> {
    await assertNotWithheld(this.db, bookId);

    const cached = await PageCitationsCacheQueries.findCachedCitations(this.db, bookId, pageNumber);

    if (cached !== undefined) {
      return cached as PageCitationsForApi;
    }
    else {
      const citations = await this.findPageCitations(bookId, pageNumber);
      if (citations !== null) {
        await PageCitationsCacheActions.saveCachedCitations(this.db, bookId, pageNumber, citations);
      }
      return citations;
    }
  }

  // getPageCitations, worked out from the citations
  private async findPageCitations(bookId: string, pageNumber: number): Promise<PageCitationsForApi | null> {
    const page = await this.findPage(bookId, pageNumber);

    if (!page) {
      return null;
    }
    else {
      const foreignCitations = await PageCitationQueries.citationsOfPage(this.db, bookId, page.page_number)
        .select((eb) => [...citation_columns(eb), 'citations.source_snippet'])
        .execute();

      const citingBooks = await PageCitationQueries.findBooks(
        this.db, [...new Set(foreignCitations.map((c) => c.source_book_id))]
      );
      const snippets    = await this.sourceSnippets(foreignCitations);

      return {
        bookId,
        pageNumber:            page.page_number,
        foreignCitations:      foreignCitations.map(to_citation_dto),
        sourceSnippets:        snippets,
        foreignCitationTitles: [...citingBooks.values()].map((b) => ({
          bookId: b.id,
          title:  b.title,
          author: b.author,
        })),
      };
    }
  }

  // Each citation's source snippet, by citation id: cached ones as they are, the others worked
  // out from their citing pages (see makeSourceSnippets) and then cached, '' for one whose marker
  // or words aren't found, so it isn't worked out again; none for those
  private async sourceSnippets(citations: {
    id: string, source_footnote_identifier: string, source_snippet: string | null,
  }[]): Promise<Record<string, string>> {
    const made = await makeSourceSnippets(this.db, citations.filter((c) => c.source_snippet === null));
    await saveSourceSnippets(this.db, made);

    const madeById = new Map(made.map((m) => [m.citationId, m.snippet]));
    return Object.fromEntries(citations.flatMap((c) => {
      const snippet = c.source_snippet ?? madeById.get(c.id) ?? '';
      return snippet.length > 0 ? [[c.id, snippet]] : [];
    }));
  }

  private findPage(bookId: string, pageNumber: number) {
    return this.db
      .selectFrom('pages')
      .select(['pages.page_number', 'pages.printed_page_number'])
      .where('pages.book_id', '=', bookId)
      .where('pages.page_number', '=', pageNumber)
      .executeTakeFirst();
  }
}
