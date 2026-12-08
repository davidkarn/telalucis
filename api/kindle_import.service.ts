// Syncing a reader's Kindle clippings ("My Clippings.txt") into their notes
// (see core/kindle_clippings.ts and model/kindle_clippings.ts). Each clipping
// new or changed is looked for in the books held: first in those of its
// title (as the Kindle names its book), then, with a quote long enough, in all
// of them (a copy of the book from elsewhere, under another title). A book
// none of whose first clippings are found anywhere isn't looked for further.
// Those not found are kept on no book, and can be looked for again (once the
// book is imported). Syncing the same file again changes nothing; a clipping
// changed on the Kindle changes its note; a note deleted isn't made again.
import { Inject, Injectable } from '@nestjs/common';
import type { Kysely } from 'kysely';
import {
  bookKeyOf, locateQuote, mergeClippings, MIN_MATCH_SCORE, MIN_TEXT_MATCH_WORDS, MIN_TITLE_MATCH_WORDS,
  parseClippings, planSync, searchWordsOf, textWords, titleForms, type Clipping,
} from '../core/kindle_clippings.ts';
import {
  KindleClippingActions, KindleClippingQueries, type ClippingPlace,
} from '../model/kindle_clippings.ts';
import { DB } from './database.module.ts';
import type { Database } from './database.ts';

// The folder notes from a Kindle go in, when none is chosen
export const KINDLE_FOLDER = 'Kindle';

// The most books of a title looked in; the passages of a search checked for a
// quote; the words of a quote searched for
const MAX_TITLE_BOOKS  = 20;
const PASSAGES_CHECKED = 5;
const MAX_SEARCH_WORDS = 30;

// How many of a book's clippings are looked for in all the books held before
// giving up on it, none found
const TEXT_TRIES = 5;

// The KindleImport schema in api.yaml
export type KindleImport = {
  // the clippings read from the file (highlights with their notes, notes on
  // their own), and the entries that couldn't be read
  clippings: number, unread: number,
  created: number, updated: number, unchanged: number,
  // whose notes were deleted, not made again
  deleted: number,
  // of those made or changed, found on a page of a book held, and not
  matched: number, unmatched: number,
};

type Place = ClippingPlace | undefined;

@Injectable()
export class KindleImportService {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {}

  // Where a quote is in these books (null: any held), if found
  private async placeIn(
    quote: string, bookIds: string[] | null, matchedBy: (bookId: string) => 'title' | 'text',
  ): Promise<Place> {
    const words    = searchWordsOf(quote, MAX_SEARCH_WORDS);
    const all      = await KindleClippingQueries.findPassagesWith(this.db, words, bookIds, false, PASSAGES_CHECKED);
    const passages = all.length > 0 || bookIds === null
      ? all
      : await KindleClippingQueries.findPassagesWith(this.db, words, bookIds, true, PASSAGES_CHECKED);
    let best: { bookId: string, pageNumber: number, score: number } | undefined;

    for (const p of passages) {
      if (best === undefined || best.score < 1) {
        // the page after too, for a quote running onto it
        const pages = await KindleClippingQueries.findPagesText(this.db, p.bookId, p.pageNumber, p.endPageNumber + 1);
        const found = locateQuote(quote, pages);

        best = found !== undefined && found.score > (best?.score ?? 0) ? { bookId: p.bookId, ...found } : best;
      }
    }

    if (best === undefined || best.score < MIN_MATCH_SCORE) {
      return undefined;
    }
    else {
      const printed = await KindleClippingQueries.findPrintedPageNumber(this.db, best.bookId, best.pageNumber);
      return {
        bookId:            best.bookId,
        pageNumber:        best.pageNumber,
        printedPageNumber: printed ?? '',
        matchedBy:         matchedBy(best.bookId),
      };
    }
  }

  // Where each of a reader's clippings is in the books held, by key; those
  // not found left out. Once one of a book's is found, the rest not found in
  // its books are all looked for in every book held (part of a collection
  // may be held under another title).
  private async placesOf(userId: string, clippings: Clipping[]): Promise<Map<string, ClippingPlace>> {
    const places = new Map<string, ClippingPlace>();

    for (const book of Map.groupBy(clippings, bookKeyOf).values()) {
      const { title, author } = book[0]!;

      const linked = await KindleClippingQueries.findLinkedBooks(this.db, userId, title, author);
      const titled = await KindleClippingQueries.findBooksTitled(this.db, titleForms(title), MAX_TITLE_BOOKS);
      // the books it may be, and how each was found
      const books = new Map<string, 'title' | 'text'>([
        ...titled.map((id) => [id, 'title'] as const),
        ...linked.map((l) => [l.bookId, l.matchedBy === 'text' ? 'text' : 'title'] as const),
      ]);
      // clippings looked for in all the books held and not found; whether one
      // has been found
      let textTries = 0;
      let found     = false;

      for (const c of book) {
        const words  = textWords(c.quote).length;
        const inBook = books.size > 0 && words >= MIN_TITLE_MATCH_WORDS
          ? await this.placeIn(c.quote, [...books.keys()], (id) => books.get(id) ?? 'title')
          : undefined;
        const tryAll = inBook === undefined && words >= MIN_TEXT_MATCH_WORDS
          && (found || textTries < TEXT_TRIES);
        const place  = tryAll ? await this.placeIn(c.quote, null, () => 'text') : inBook;

        if (place !== undefined) {
          places.set(c.key, place);
          books.set(place.bookId, books.get(place.bookId) ?? place.matchedBy);
          found = true;
        }
        else {
          textTries += tryAll ? 1 : 0;
        }
      }
    }

    return places;
  }

  // Sync a reader's clippings file into their notes; those made go in the
  // folder given, else their Kindle folder
  async importClippings(userId: string, text: string, folderId: string | null): Promise<KindleImport> {
    const { entries, unread } = parseClippings(text);
    const clippings           = mergeClippings(entries);
    const stored              = await KindleClippingQueries.findClippings(this.db, userId);
    const unmatched           = new Set((await KindleClippingQueries.findUnmatched(this.db, userId)).map((c) => c.id));
    const steps               = planSync(stored, clippings);
    // those to look for: the new, the changed in their quote, and the changed
    // whose page wasn't found before
    const toPlace = steps.flatMap((s) => (
      'create' in s ? [s.create]
        : 'update' in s && (s.quoteChanged || unmatched.has(s.id)) ? [s.update]
          : []
    ));
    const places  = await this.placesOf(userId, toPlace);
    const creates = steps.filter((s) => 'create' in s);

    await this.db.transaction().execute(async(trx) => {
      const folder = folderId ?? (creates.length > 0
        ? await KindleClippingActions.findOrCreateFolder(trx, userId, KINDLE_FOLDER)
        : null);

      for (const s of steps) {
        if ('create' in s) {
          await KindleClippingActions.createClipping(trx, userId, s.create, places.get(s.create.key), folder);
        }
        else if ('update' in s) {
          const looked = s.quoteChanged || unmatched.has(s.id);
          // looked for again: its page as found (or none, its quote changed);
          // not: left as it was
          const place = !looked ? undefined
            : places.get(s.update.key) ?? (s.quoteChanged ? null : undefined);
          await KindleClippingActions.updateClipping(
            trx, s.id, s.noteId, s.update, { quote: s.quoteChanged, body: s.bodyChanged }, place,
          );
        }
      }
    });

    return {
      clippings: clippings.length,
      unread,
      created:   creates.length,
      updated:   steps.filter((s) => 'update' in s).length,
      unchanged: steps.filter((s) => 'unchanged' in s).length,
      deleted:   steps.filter((s) => 'deleted' in s).length,
      matched:   toPlace.filter((c) => places.has(c.key)).length,
      unmatched: toPlace.filter((c) => !places.has(c.key)).length,
    };
  }

  // Look again for the pages of a reader's clippings not found before (a
  // book imported since); how many were found, and how many still aren't
  async rematch(userId: string): Promise<{ matched: number, unmatched: number }> {
    const unmatched = await KindleClippingQueries.findUnmatched(this.db, userId);
    const places    = await this.placesOf(userId, unmatched.map((c) => ({ ...c, addedAt: null })));

    await this.db.transaction().execute(async(trx) => {
      for (const c of unmatched.filter((u) => places.has(u.key) && u.noteId !== null)) {
        await KindleClippingActions.updateClipping(
          trx, c.id, c.noteId!, { ...c, addedAt: null }, { quote: false, body: false }, places.get(c.key),
        );
      }
    });

    return { matched: places.size, unmatched: unmatched.length - places.size };
  }
}
