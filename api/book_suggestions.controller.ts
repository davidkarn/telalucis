// Books readers suggest the library add (POST /book-suggestions; see
// core/book_suggestions.ts): kept as suggestions, and sent by email to the
// site's owner as the contact form's messages are (see lib/mailer.ts).
// Anyone may suggest, signed in or not, 30 times an hour from one address
// (429 past it); a form a robot filled in (its hidden field filled) is taken
// as sent and dropped. A suggestion kept is kept though its email can't be
// sent.
import { BadRequestException, Body, Controller, HttpCode, HttpException, Inject, Post, Req } from '@nestjs/common';
import type { Request } from 'express';
import type { Kysely } from 'kysely';
import { bookSuggestionOf, suggestionEmail } from '../core/book_suggestions.ts';
import { contactAllowed, isSpam } from '../core/contact.ts';
import { mailConfigured, sendToOwner } from '../lib/mailer.ts';
import { BookSuggestionActions } from '../model/book_suggestions.ts';
import type { SessionUser } from '../model/users.ts';
import { DB } from './database.module.ts';
import type { Database } from './database.ts';

// When each address last suggested books (kept in memory: lost on a
// restart, which only forgives a few)
const sentFrom = new Map<string, number[]>();

@Controller('book-suggestions')
export class BookSuggestionsController {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {}

  @Post()
  @HttpCode(204)
  async suggest(@Req() req: Request, @Body() body: unknown): Promise<void> {
    const form = bookSuggestionOf(body);

    if ('error' in form) {
      throw new BadRequestException(form.error);
    }
    else if (isSpam(body)) {
      return;
    }

    const address           = req.ip ?? 'unknown';
    const now               = Date.now();
    const { allowed, kept } = contactAllowed(sentFrom.get(address) ?? [], now);
    if (!allowed) {
      sentFrom.set(address, kept);
      throw new HttpException('You\'ve suggested several books already: try again in an hour', 429);
    }
    sentFrom.set(address, [...kept, now]);

    const user = (req.user as SessionUser | undefined) ?? null;
    const id   = await BookSuggestionActions.saveSuggestion(this.db, form, user?.id ?? null);

    if (mailConfigured()) {
      try {
        await sendToOwner({
          ...suggestionEmail(form, id),
          ...(form.email.length > 0 ? { replyTo: form.email } : {}),
          fromName: form.name.length > 0 ? form.name : 'A reader',
        });
      }
      catch (e) {
        console.error(`book-suggestions: couldn't send suggestion ${ id }: ${ e instanceof Error ? e.message : String(e) }`);
      }
    }
  }
}
