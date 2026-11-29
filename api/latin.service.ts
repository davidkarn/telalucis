// The words of Latin pages, as the Latin dictionaries read them (see
// core/latin_words.ts and migrations/0042_create_latin_dictionary.ts): a
// book's page's, or a Latin parallel text's on a page, each word read as the
// dictionary words it may be; and a word's dictionaries' entries.
import { Inject, Injectable } from '@nestjs/common';
import type { Kysely } from 'kysely';
import { DB } from './database.module';
import type { Database } from './database';
import { assertNotWithheld } from './copyright';
import {
  candidateForms, readTokens, wordsOfHtml,
  type DictionaryWord, type LewisShortEntry, type LexiconEntry, type PageWords, type WiktionaryEntry,
} from '../core/latin_words.ts';
import { BookTextQueries } from '../model/book_text.ts';
import { LatinDictionaryQueries } from '../model/latin_dictionary.ts';
import { ParallelTextQueries } from '../model/parallel_texts.ts';

@Injectable()
export class LatinService {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {}

  // GET /books/{bookId}/pages/{pageId}/words: the words of a page of the
  // book's own text; none on a page with none
  async getPageWords(bookId: string, pageNumber: number): Promise<PageWords> {
    await assertNotWithheld(this.db, bookId);
    return this.wordsOf(await BookTextQueries.findPageHtml(this.db, bookId, pageNumber));
  }

  // GET /books/{bookId}/pages/{pageId}/parallel/{parallelTextId}/words: the
  // words of a parallel text's blocks on a page; null when the book has no
  // such parallel text
  async getParallelPageWords(
    bookId: string, parallelTextId: string, pageNumber: number,
  ): Promise<PageWords | null> {
    await assertNotWithheld(this.db, bookId);

    const text = await ParallelTextQueries.findParallelText(this.db, bookId, parallelTextId);

    if (text === undefined) {
      return null;
    }
    else {
      const blocks = await ParallelTextQueries.findParallelBlocks(this.db, text.id, pageNumber);
      return this.wordsOf(blocks.map((b) => b.html));
    }
  }

  // GET /latin/words/{key}: every dictionary's entries for a lookup key
  async getWord(key: string): Promise<DictionaryWord> {
    const entries = await LatinDictionaryQueries.findEntries(this.db, key);
    const of      = <T>(source: string) => entries.filter((e) => e.source === source).map((e) => e.entry as T);

    return {
      key,
      wiktionary: of<WiktionaryEntry>('wiktionary'),
      lewisShort: of<LewisShortEntry>('lewis_short'),
      lexicon:    of<LexiconEntry>('lexicon'),
    };
  }

  // The words of HTML blocks, each read (see readTokens), and the dictionary
  // words they may be
  private async wordsOf(html: string[]): Promise<PageWords> {
    const tokens                       = html.flatMap(wordsOfHtml);
    const { hits, summaries, weights } = await LatinDictionaryQueries.findFormHits(this.db, candidateForms(tokens));
    const read                         = readTokens(tokens, hits, summaries, weights);
    const used                         = new Set(Object.values(read).flatMap((t) => t.readings.map((r) => r.wordId)));

    return {
      tokens: read,
      words:  Object.fromEntries([...used].map((id) => [id, summaries.get(id)!])),
    };
  }
}
