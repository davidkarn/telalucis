// POST /views: the web app reports a page of a book shown to a reader, kept
// for analytics with an anonymous id of the visitor (see core/page_views.ts).
// Views of readers not signed in, from bots and from browsers asking not to
// be tracked are taken and not kept, as are those of books there are none of: 204 either way, so the
// app needn't care. It answers before the view is kept.
import {
  BadRequestException, Body, Controller, HttpCode, Inject, Injectable, Logger, Post, Req,
} from '@nestjs/common';
import type { Request } from 'express';
import type { Kysely } from 'kysely';
import {
  clientIp, dayOf, isCounted, newSalt, reportedView, visitorId, type ReportedView,
} from '../core/page_views.ts';
import { PageViewActions } from '../model/page_views.ts';
import { DB } from './database.module.ts';
import type { Database } from './database.ts';

const logger = new Logger('PageViews');

@Injectable()
export class PageViewsService {
  // the day's salt, kept here once read (or made) for the day
  private salt: { day: string, salt: string } | null = null;

  constructor(@Inject(DB) private readonly db: Kysely<Database>) {}

  private async saltOf(day: string): Promise<string> {
    if (this.salt?.day === day) {
      return this.salt.salt;
    }
    else {
      const salt = await PageViewActions.findOrCreateSalt(this.db, day, newSalt());
      this.salt  = { day, salt };
      return salt;
    }
  }

  // (what it needs of the request read first: it's kept after answering, the
  // request's socket maybe gone by then)
  async record(view: ReportedView, req: Request): Promise<void> {
    const signedIn = req.user !== undefined && req.user !== null;

    if (isCounted(req.headers, signedIn)) {
      const ip        = clientIp(req.headers, req.socket.remoteAddress);
      const userAgent = req.headers['user-agent'] ?? '';
      const salt      = await this.saltOf(dayOf(new Date()));

      await PageViewActions.savePageView(this.db, {
        ...view, visitorId: visitorId(salt, ip, userAgent), signedIn,
      });
    }
  }
}

@Controller('views')
export class PageViewsController {
  constructor(@Inject(PageViewsService) private readonly views: PageViewsService) {}

  @Post()
  @HttpCode(204)
  report(@Body() body: unknown, @Req() req: Request): void {
    const view = reportedView(body);

    if ('error' in view) {
      throw new BadRequestException(view.error);
    }
    else {
      // kept after answering, the database being a round trip away and the
      // app not waiting on it; a view that can't be kept is logged, not the
      // reader's problem
      void this.views.record(view, req).catch((e: unknown) => {
        const message = e instanceof Error ? e.message : String(e);
        logger.error(`couldn't record a view of ${ view.bookId }: ${ message }`);
      });
    }
  }
}
