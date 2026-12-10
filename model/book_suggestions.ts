// Books readers suggest the library add (book_suggestions; see
// core/book_suggestions.ts and migrations/0056_create_book_suggestions.ts)
import type { Kysely } from 'kysely';
import type { Database } from '../api/database.ts';
import type { BookSuggestion } from '../core/book_suggestions.ts';

// Keep a suggestion, by the reader signed in if any; its id
const saveSuggestion = async(
  db: Kysely<Database>, s: BookSuggestion, userId: string | null,
): Promise<string> => (
  (await db.insertInto('book_suggestions')
    .values({ title: s.title, author: s.author, url: s.url, name: s.name, email: s.email, user_id: userId })
    .returning('id')
    .executeTakeFirstOrThrow()).id
);

export const BookSuggestionActions = { saveSuggestion };
