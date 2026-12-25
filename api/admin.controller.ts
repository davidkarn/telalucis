// The admin panel's endpoints (the frontend's /tl-admin): signing in and out, and the dashboard,
// which only a signed-in admin can read (see AdminGuard and core/admin_auth.ts)
import {
  BadRequestException, Body, ConflictException, Controller, Get, HttpCode, Inject, NotFoundException, Param, Post,
  Query, Req, Res, ServiceUnavailableException, UnauthorizedException, UseGuards,
} from '@nestjs/common';
import { COPYRIGHT_FILTERS, COPYRIGHT_SORTS } from '../model/copyright_status_checks';
import { COPYRIGHT_STATUSES } from '../core/copyright_status';
import { CITATION_MATCHES } from '../model/citations';
import { BOOK_SORTS } from '../model/books';
import { QUEUE_STATUSES } from '../core/queued_books';
import { DEFAULT_ANALYTICS_DAYS, MAX_ANALYTICS_DAYS } from '../core/analytics.ts';
import { QUEUED_BOOK_SORTS } from '../model/queued_book_imports';
import { enum_param, int_param, string_param } from './params';
import {
  adminCredentials, adminSignInMethods, isAdmin, SESSION_MS, sessionCookieHeader, sessionToken,
} from '../core/admin_auth';
import { AdminGuard, isAdminRequest, type AdminRequest } from './admin.guard';

// The AdminSession schema: whether signed in, and the ways of signing in there are
const adminSession = (signedIn: boolean) => {
  const methods = adminSignInMethods(process.env);
  return { signedIn, passwordSignIn: methods.password, googleSignIn: methods.google };
};
import { AdminService } from './admin.service';

type CookieResponse = { setHeader: (name: string, value: string) => unknown };

@Controller('admin')
export class AdminController {
  constructor(@Inject(AdminService) private readonly admin: AdminService) {}

  // Whether this browser is signed in
  @Get('session')
  session(@Req() req: AdminRequest) {
    return adminSession(isAdminRequest(req));
  }

  // Sign in with ADMIN_USERNAME and ADMIN_PASSWORD: sets the session cookie. 401 for anything else.
  @Post('login')
  @HttpCode(200)
  login(
    @Body() body: { username?: unknown, password?: unknown } | undefined,
    @Req() req: AdminRequest,
    @Res({ passthrough: true }) res: CookieResponse,
  ) {
    const admin = adminCredentials(process.env);
    const now   = Date.now();

    if (!admin) {
      throw new ServiceUnavailableException('Signing in with a password is off: ADMIN_USERNAME and ADMIN_PASSWORD are not set');
    }
    else if (!isAdmin({ username: body?.username, password: body?.password }, admin)) {
      throw new UnauthorizedException('Wrong username or password');
    }
    else {
      const expiresAt = now + SESSION_MS;
      res.setHeader('Set-Cookie', sessionCookieHeader(sessionToken(expiresAt, admin), expiresAt, now, req.secure));
      return adminSession(true);
    }
  }

  // Sign out: ends the session cookie, and the Google sign-in if signed in with Google
  @Post('logout')
  @HttpCode(200)
  async logout(@Req() req: AdminRequest, @Res({ passthrough: true }) res: CookieResponse) {
    res.setHeader('Set-Cookie', sessionCookieHeader(null, 0, Date.now(), req.secure));

    if (req.user !== undefined && req.logout !== undefined) {
      const logout = req.logout;
      await new Promise<void>((resolve, reject) => logout((e) => e ? reject(e) : resolve()));
    }
    return adminSession(false);
  }

  // The queue's status counts and the books next up
  @Get('dashboard')
  @UseGuards(AdminGuard)
  dashboard() {
    return this.admin.dashboard();
  }

  // A page of the citations, searched by title, author and raw text and filtered by whether
  // they're matched to the book they cite, by author then title
  @Get('citations')
  @UseGuards(AdminGuard)
  async citations(
    @Query('query') query?: unknown,
    @Query('sourceBookId') sourceBookId?: unknown,
    @Query('matched') matched?: unknown,
    @Query('offset') offset?: unknown,
    @Query('length') length?: unknown,
  ) {
    const book             = string_param('sourceBookId', sourceBookId);
    const { items, count } = await this.admin.citations({
      sourceBookId: book === undefined || book.length === 0 ? undefined : book,
      // further than the other paged endpoints: there are hundreds of thousands of citations
      offset:       int_param('offset', offset, 0, 0, 10000000),
      length:       int_param('length', length, 50, 1, 200),
      query:        string_param('query', query) ?? '',
      match:        enum_param('matched', matched, CITATION_MATCHES, 'all'),
    });

    return { meta: { count }, items };
  }

  // A page of the books with their citation counts, searched by title and author, sorted by
  // title or by citations from them
  @Get('books')
  @UseGuards(AdminGuard)
  async books(
    @Query('query') query?: unknown,
    @Query('sort') sort?: unknown,
    @Query('offset') offset?: unknown,
    @Query('length') length?: unknown,
  ) {
    const { items, count } = await this.admin.books({
      query:  string_param('query', query) ?? '',
      sort:   enum_param('sort', sort, BOOK_SORTS, 'title'),
      offset: int_param('offset', offset, 0, 0, 100000),
      length: int_param('length', length, 50, 1, 200),
    });

    return { meta: { count }, items };
  }

  // A page of the queued books, by status or by when they were created or updated, searched by
  // title and author and filtered by status
  @Get('queued-books')
  @UseGuards(AdminGuard)
  async queuedBooks(
    @Query('query') query?: unknown,
    @Query('status') status?: unknown,
    @Query('sort') sort?: unknown,
    @Query('offset') offset?: unknown,
    @Query('length') length?: unknown,
  ) {
    const only             = enum_param('status', status, [...QUEUE_STATUSES, 'all'], 'all');
    const { items, count } = await this.admin.queuedBooks({
      query:  string_param('query', query) ?? '',
      status: only === 'all' ? undefined : only,
      sort:   enum_param('sort', sort, QUEUED_BOOK_SORTS, 'status'),
      offset: int_param('offset', offset, 0, 0, 100000),
      length: int_param('length', length, 50, 1, 200),
    });

    return { meta: { count }, items };
  }

  // Move a queued book to the top of the queue: it's taken next of those with its status
  @Post('queued-books/:id/move-to-top')
  @HttpCode(200)
  @UseGuards(AdminGuard)
  async moveQueuedBookToTop(@Param('id') id: string) {
    if (!/^\d+$/.test(id)) {
      throw new BadRequestException('id must be a queued book\'s number');
    }
    else if (!await this.admin.moveQueuedBookToTop(id)) {
      throw new NotFoundException(`No queued book ${ id }`);
    }
    else {
      return { id };
    }
  }

  // Move a queued book to the bottom of the queue: it's taken last of those with its status
  @Post('queued-books/:id/move-to-bottom')
  @HttpCode(200)
  @UseGuards(AdminGuard)
  async moveQueuedBookToBottom(@Param('id') id: string) {
    if (!/^\d+$/.test(id)) {
      throw new BadRequestException('id must be a queued book\'s number');
    }
    else if (!await this.admin.moveQueuedBookToBottom(id)) {
      throw new NotFoundException(`No queued book ${ id }`);
    }
    else {
      return { id };
    }
  }

  // Put a book stuck importing (processingContents) back in the queue
  // (inProgress), for process-ocred-books to import again
  @Post('queued-books/:id/reset-import')
  @HttpCode(200)
  @UseGuards(AdminGuard)
  async resetQueuedBookImport(@Param('id') id: string) {
    if (!/^\d+$/.test(id)) {
      throw new BadRequestException('id must be a queued book\'s number');
    }
    else {
      const result = await this.admin.resetStuckImport(id);

      if (result === 'notFound') {
        throw new NotFoundException(`No queued book ${ id }`);
      }
      else if (result === 'notImporting') {
        throw new ConflictException(`Queued book ${ id } isn't importing`);
      }
      else {
        return { id, status: 'inProgress' };
      }
    }
  }

  // A page of the books with their latest copyright status checks, searched by title and author,
  // filtered by status (or never checked) and sorted by title, status or when last checked
  @Get('copyright')
  @UseGuards(AdminGuard)
  async copyright(
    @Query('query') query?: unknown,
    @Query('status') status?: unknown,
    @Query('sort') sort?: unknown,
    @Query('offset') offset?: unknown,
    @Query('length') length?: unknown,
  ) {
    const { items, count } = await this.admin.bookCopyrights({
      query:  string_param('query', query) ?? '',
      filter: enum_param('status', status, COPYRIGHT_FILTERS, 'all'),
      sort:   enum_param('sort', sort, COPYRIGHT_SORTS, 'title'),
      offset: int_param('offset', offset, 0, 0, 100000),
      length: int_param('length', length, 50, 1, 200),
    });

    return { meta: { count }, items };
  }

  // Set a book's copyright status by hand
  @Post('copyright/:bookId')
  @HttpCode(200)
  @UseGuards(AdminGuard)
  async setCopyright(
    @Param('bookId') bookId: string,
    @Body() body: { status?: unknown, notes?: unknown } | undefined,
  ) {
    const notes = body?.notes ?? '';
    if (body?.status === undefined || body.status === '') {
      throw new BadRequestException(`status is required: one of ${ COPYRIGHT_STATUSES.join(', ') }`);
    }
    else if (typeof notes !== 'string') {
      throw new BadRequestException('notes must be a string');
    }
    else {
      const status = enum_param('status', body.status, COPYRIGHT_STATUSES, 'likely_copyrighted');
      const book   = await this.admin.setBookCopyright(bookId, status, notes.trim());

      if (book === null) {
        throw new NotFoundException(`No book with id ${ bookId }`);
      }
      else {
        return book;
      }
    }
  }

  // Readers' sessions, the books and pages read, and the accounts,
  // conversations and notes made, over the last ?days= days (30)
  @Get('analytics')
  @UseGuards(AdminGuard)
  analytics(@Query('days') days?: unknown) {
    return this.admin.analytics(int_param('days', days, DEFAULT_ANALYTICS_DAYS, 1, MAX_ANALYTICS_DAYS));
  }

  // The queued books and pages scanned, imported and crawled over the last
  // ?days= days (30), and in all
  @Get('import-stats')
  @UseGuards(AdminGuard)
  importStats(@Query('days') days?: unknown) {
    return this.admin.importStats(int_param('days', days, DEFAULT_ANALYTICS_DAYS, 1, MAX_ANALYTICS_DAYS));
  }

  // The footnote extraction insights with their scores
  @Get('citation-insights')
  @UseGuards(AdminGuard)
  citationInsights() {
    return this.admin.citationInsights();
  }

  // A page of the readers whose chat messages were flagged, the latest
  // flagged first; ?suspended=true for those whose chat is suspended only
  @Get('chat-readers')
  @UseGuards(AdminGuard)
  async chatReaders(
    @Query('suspended') suspended?: unknown,
    @Query('offset') offset?: unknown,
    @Query('length') length?: unknown,
  ) {
    const { items, count } = await this.admin.chatReaders({
      suspended: enum_param('suspended', suspended, ['true', 'false'], 'false') === 'true',
      offset:    int_param('offset', offset, 0, 0, 100000),
      length:    int_param('length', length, 50, 1, 200),
    });
    return { meta: { count }, items };
  }

  // A reader's latest flags, with the messages flagged
  @Get('chat-readers/:userId/flags')
  @UseGuards(AdminGuard)
  async chatReaderFlags(@Param('userId') userId: string, @Query('length') length?: unknown) {
    return { items: await this.admin.chatReaderFlags(readerId(userId), int_param('length', length, 20, 1, 100)) };
  }

  // Suspend a reader's chat, with the reason they're shown ({reason})
  @Post('chat-readers/:userId/suspend')
  @HttpCode(200)
  @UseGuards(AdminGuard)
  async suspendChat(@Param('userId') userId: string, @Body() body: unknown) {
    const raw    = (body as { reason?: unknown } | null)?.reason;
    const reason = typeof raw === 'string' ? raw.trim().slice(0, 500) : '';
    if (!await this.admin.setChatSuspension(readerId(userId), reason)) {
      throw new NotFoundException(`No reader ${ userId }`);
    }
    return { userId, suspended: true };
  }

  // Lift a reader's chat suspension
  @Post('chat-readers/:userId/unsuspend')
  @HttpCode(200)
  @UseGuards(AdminGuard)
  async unsuspendChat(@Param('userId') userId: string) {
    if (!await this.admin.setChatSuspension(readerId(userId), null)) {
      throw new NotFoundException(`No reader ${ userId }`);
    }
    return { userId, suspended: false };
  }
}

// A reader's id in a path; 400 for one that isn't
const readerId = (raw: string): string => {
  if (!/^[1-9]\d{0,17}$/.test(raw)) {
    throw new BadRequestException('userId must be a reader\'s number');
  }
  else {
    return raw;
  }
};
