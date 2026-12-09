// Readers' personal tokens (api_tokens; see core/api_tokens.ts): theirs,
// listed and made and deleted, and the reader a token is of.
import type { Kysely } from 'kysely';
import type { Database } from '../api/database.ts';
import { TOKEN_USE_NOTED_MS, type ApiToken } from '../core/api_tokens.ts';
import { UserQueries, type SessionUser } from './users.ts';

type TokenRow = { id: string, name: string, created_at: Date, last_used_at: Date | null };

const tokenOf = (r: TokenRow): ApiToken => ({
  id:         r.id,
  name:       r.name,
  createdAt:  r.created_at.toISOString(),
  lastUsedAt: r.last_used_at?.toISOString() ?? null,
});

// A reader's tokens, the latest first
const findTokens = async(db: Kysely<Database>, userId: string): Promise<ApiToken[]> => (
  (await db.selectFrom('api_tokens').select(['id', 'name', 'created_at', 'last_used_at'])
    .where('user_id', '=', userId)
    .orderBy('created_at', 'desc')
    .execute()).map(tokenOf)
);

// The reader a token (by its hash) is of, noting it's been used (at most so
// often); undefined for none
const findTokenUser = async(db: Kysely<Database>, hash: string): Promise<SessionUser | undefined> => {
  const token = await db.selectFrom('api_tokens').select(['id', 'user_id', 'last_used_at'])
    .where('token_hash', '=', hash)
    .executeTakeFirst();

  if (token === undefined) {
    return undefined;
  }
  else {
    if (token.last_used_at === null || Date.now() - token.last_used_at.getTime() > TOKEN_USE_NOTED_MS) {
      await db.updateTable('api_tokens').set({ last_used_at: new Date() }).where('id', '=', token.id).execute();
    }
    return UserQueries.findSessionUser(db, token.user_id);
  }
};

const countTokens = async(db: Kysely<Database>, userId: string): Promise<number> => (
  Number((await db.selectFrom('api_tokens').select((e) => e.fn.countAll<string>().as('n'))
    .where('user_id', '=', userId)
    .executeTakeFirstOrThrow()).n)
);

const createToken = async(db: Kysely<Database>, userId: string, name: string, hash: string): Promise<ApiToken> => (
  tokenOf(await db.insertInto('api_tokens')
    .values({ user_id: userId, name, token_hash: hash })
    .returning(['id', 'name', 'created_at', 'last_used_at'])
    .executeTakeFirstOrThrow())
);

// Delete one of a reader's tokens; whether there was one to delete
const deleteToken = async(db: Kysely<Database>, userId: string, id: string): Promise<boolean> => (
  (await db.deleteFrom('api_tokens').where('id', '=', id).where('user_id', '=', userId)
    .executeTakeFirst()).numDeletedRows > 0n
);

export const ApiTokenQueries = { findTokens, findTokenUser, countTokens };

export const ApiTokenActions = { createToken, deleteToken };
