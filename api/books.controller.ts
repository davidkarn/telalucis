import { Controller, Get, Inject, NotFoundException, Param, Query, UseInterceptors } from '@nestjs/common';
import { BooksService } from './books.service';
import { LatinService } from './latin.service';
import { idList } from './categories.controller.ts';
import { id_param, int_param, optional_int_param, paging_params, string_param } from './params';
import { PublicCacheInterceptor } from './public_cache.interceptor.ts';

// Every answer here is the same for every reader, so shared caches may keep them (see
// PublicCacheInterceptor)
// The most pages asked for at once (GET /books/{bookId}/pages): a reading section's (see
// core/reading_sections.ts) are a dozen or so
const MAX_PAGES_AT_ONCE = 60;

@Controller('books')
@UseInterceptors(PublicCacheInterceptor)
export class BooksController {
  constructor(
    @Inject(BooksService) private readonly books: BooksService,
    @Inject(LatinService) private readonly latin: LatinService,
  ) {}

  @Get()
  async list(
    @Query('offset') offset?: unknown,
    @Query('length') length?: unknown,
    @Query('query') query?: unknown,
    @Query('authorId') authorId?: unknown,
    @Query('journalIssueId') journalIssueId?: unknown,
    @Query('language') language?: unknown,
    @Query('categoryIds') categoryIds?: unknown,
  ) {
    const author           = string_param('authorId', authorId);
    const issue            = string_param('journalIssueId', journalIssueId);
    const { items, count } = await this.books.search({
      ...paging_params(offset, length),
      query:          string_param('query', query),
      authorId:       author === undefined ? undefined : id_param('authorId', author),
      journalIssueId: issue === undefined ? undefined : id_param('journalIssueId', issue),
      language:       string_param('language', language),
      categoryIds:    idList('categoryIds', categoryIds),
    });

    return { meta: { count }, items };
  }

  // The books cited most by the others, the most first (?language=la: only
  // Latin ones); declared before :bookId, which would take it for an id
  @Get('most-cited')
  async mostCited(@Query('length') length?: unknown, @Query('language') language?: unknown) {
    return {
      items: await this.books.mostCited({
        length:   int_param('length', length, 12, 1, 50),
        language: string_param('language', language),
      }),
    };
  }

  @Get(':bookId')
  async get(
    @Param('bookId') bookId: string,
    @Query('volume') volume?: unknown,
    @Query('pageId') pageId?: unknown,
  ) {
    const book = await this.books.get(bookId, {
      volume: optional_int_param('volume', volume, 1, 100000),
      pageId: optional_int_param('pageId', pageId, 1, 1000000),
    });

    if (!book) {
      throw new NotFoundException(`No book with id ${ bookId }, or no such volume`);
    }
    else {
      return book;
    }
  }

  // What the book's own page shows besides its text (see BooksService.overview)
  @Get(':bookId/overview')
  async getOverview(@Param('bookId') bookId: string, @Query('length') length?: unknown) {
    const overview = await this.books.overview(bookId, int_param('length', length, 8, 1, 30));

    if (overview === undefined) {
      throw new NotFoundException(`No book with id ${ bookId }`);
    }
    else {
      return overview;
    }
  }

  // The book's pageOrder with each page's citations counted, replacing GET /books/{bookId}'s
  // placeholder (opened the same way: volume, or pageId)
  @Get(':bookId/pageOrder')
  async getPageOrder(
    @Param('bookId') bookId: string,
    @Query('volume') volume?: unknown,
    @Query('pageId') pageId?: unknown,
  ) {
    const pageOrder = await this.books.getPageOrder(bookId, {
      volume: optional_int_param('volume', volume, 1, 100000),
      pageId: optional_int_param('pageId', pageId, 1, 1000000),
    });

    if (!pageOrder) {
      throw new NotFoundException(`No book with id ${ bookId }, or no such volume`);
    }
    else {
      return pageOrder;
    }
  }

  // The citations of a page in other books, and those books' titles and authors
  @Get(':bookId/pages/:pageId/citations')
  async getPageCitations(@Param('bookId') bookId: string, @Param('pageId') pageId: string) {
    const pageNumber = int_param('pageId', pageId, 1, 1, 1000000);
    const citations  = await this.books.getPageCitations(bookId, pageNumber);

    if (!citations) {
      throw new NotFoundException(`No page ${ pageId } in book ${ bookId }`);
    }
    else {
      return citations;
    }
  }

  // A text shown beside the book's own: its blocks on the page
  // the words of a Latin parallel text on the page, read by the Latin dictionaries
  @Get(':bookId/pages/:pageId/parallel/:parallelTextId/words')
  async getParallelPageWords(
    @Param('bookId') bookId: string, @Param('pageId') pageId: string,
    @Param('parallelTextId') parallelTextId: string,
  ) {
    const pageNumber = int_param('pageId', pageId, 1, 1, 1000000);
    const words      = await this.latin.getParallelPageWords(
      bookId, id_param('parallelTextId', parallelTextId), pageNumber,
    );

    if (!words) {
      throw new NotFoundException(`Book ${ bookId } has no parallel text ${ parallelTextId }`);
    }
    else {
      return words;
    }
  }

  // the words of the page's own text, when it's Latin, read by the Latin dictionaries
  @Get(':bookId/pages/:pageId/words')
  getPageWords(@Param('bookId') bookId: string, @Param('pageId') pageId: string) {
    return this.latin.getPageWords(bookId, int_param('pageId', pageId, 1, 1, 1000000));
  }

  @Get(':bookId/pages/:pageId/parallel/:parallelTextId')
  async getParallelPage(
    @Param('bookId') bookId: string, @Param('pageId') pageId: string,
    @Param('parallelTextId') parallelTextId: string,
  ) {
    const pageNumber = int_param('pageId', pageId, 1, 1, 1000000);
    const page       = await this.books.getParallelPage(
      bookId, id_param('parallelTextId', parallelTextId), pageNumber,
    );

    if (!page) {
      throw new NotFoundException(`Book ${ bookId } has no parallel text ${ parallelTextId }`);
    }
    else {
      return page;
    }
  }

  // A stretch of a book's pages (a reading section's), from `from` to `to`: those there, in order
  @Get(':bookId/pages')
  getPages(@Param('bookId') bookId: string, @Query('from') from?: unknown, @Query('to') to?: unknown) {
    const first = int_param('from', from, 1, 1, 1000000);
    const last  = int_param('to', to, first, first, first + MAX_PAGES_AT_ONCE - 1);
    return this.books.getPages(bookId, first, last);
  }

  @Get(':bookId/pages/:pageId')
  async getPage(@Param('bookId') bookId: string, @Param('pageId') pageId: string) {
    const pageNumber = int_param('pageId', pageId, 1, 1, 1000000);
    const page       = await this.books.getPage(bookId, pageNumber);

    if (!page) {
      throw new NotFoundException(`No page ${ pageId } in book ${ bookId }`);
    }
    else {
      return page;
    }
  }
}
