// The contact form (POST /contact; see core/contact.ts): a reader's message,
// or a report of an error on a page, sent by email to the site's owner (see
// lib/mailer.ts). Anyone may write, signed in or not, 30 times an hour
// from one address (429 past it); a form a robot filled in (its hidden field
// filled) is taken as sent and dropped. 503 when mail isn't configured or
// can't be sent.
import {
  BadRequestException, Body, Controller, HttpCode, HttpException, Inject, Post, Req,
  ServiceUnavailableException,
} from '@nestjs/common';
import type { Request } from 'express';
import type { Kysely } from 'kysely';
import { contactAllowed, contactEmail, contactMessageOf, isSpam } from '../core/contact.ts';
import { mailConfigured, sendToOwner } from '../lib/mailer.ts';
import { BookQueries } from '../model/books.ts';
import { DB } from './database.module.ts';
import type { Database } from './database.ts';

// When each address last sent messages (kept in memory: lost on a restart,
// which only forgives a few)
const sentFrom = new Map<string, number[]>();

// The site's address, for the reported page's: PUBLIC_URL, else the one the
// request came to
const siteUrlOf = (req: Request): string => process.env.PUBLIC_URL ?? `${ req.protocol }://${ req.get('host') ?? 'localhost' }`;

@Controller('contact')
export class ContactController {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {}

  @Post()
  @HttpCode(204)
  async send(@Req() req: Request, @Body() body: unknown): Promise<void> {
    const form = contactMessageOf(body);

    if ('error' in form) {
      throw new BadRequestException(form.error);
    }
    else if (isSpam(body)) {
      return;
    }
    else if (!mailConfigured()) {
      throw new ServiceUnavailableException('The contact form is not available right now');
    }

    const address          = req.ip ?? 'unknown';
    const now              = Date.now();
    const { allowed, kept } = contactAllowed(sentFrom.get(address) ?? [], now);
    if (!allowed) {
      sentFrom.set(address, kept);
      throw new HttpException('You\'ve sent several messages already: try again in an hour', 429);
    }

    const page  = form.report === null
      ? null
      : await BookQueries.findPageWithBook(this.db, form.report.bookId, form.report.pageNumber) ?? null;
    const email = contactEmail(form, page, siteUrlOf(req));

    try {
      await sendToOwner({ ...email, replyTo: form.email, fromName: form.name });
      sentFrom.set(address, [...kept, now]);
    }
    catch (e) {
      console.error(`contact: couldn't send a message from ${ form.email }: ${ e instanceof Error ? e.message : String(e) }`);
      throw new ServiceUnavailableException('Your message couldn\'t be sent: please try again later');
    }
  }
}
