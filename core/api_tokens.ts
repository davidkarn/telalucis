// Readers' personal tokens, for an app of theirs to sync their notes with
// (an Obsidian vault; see migrations/0054_note_sync.ts and
// api/api_tokens.middleware.ts): made of random bytes, kept only as their
// SHA-256, sent as "Authorization: Bearer <token>", and good only for their
// notes and folders. Pure functions.
import { createHash } from 'node:crypto';

// What a token starts with, to tell it apart (and find it, if it leaks)
export const TOKEN_PREFIX = 'tl_';

export const MAX_TOKEN_NAME_LENGTH = 100;
export const MAX_TOKENS = 20;

// The token API.yaml's ApiToken schema describes: without the token itself,
// shown once when made
export type ApiToken = { id: string, name: string, createdAt: string, lastUsedAt: string | null };

// A token of these random bytes (32 of them)
export const tokenOf = (random: Buffer): string => `${ TOKEN_PREFIX }${ random.toString('base64url') }`;

export const tokenHashOf = (token: string): string => createHash('sha256').update(token).digest('hex');

// The token an Authorization header sends; null for none; undefined for one
// that isn't a token of ours
export const bearerTokenOf = (header: string | undefined): string | null | undefined => {
  const m = header === undefined ? null : /^Bearer\s+(\S+)\s*$/i.exec(header);

  if (header === undefined || header.trim().length === 0) {
    return null;
  }
  else if (m === null || !m[1]!.startsWith(TOKEN_PREFIX) || m[1]!.length > 200) {
    return undefined;
  }
  else {
    return m[1]!;
  }
};

// Whether a token is good for a request to this path: the reader's notes and
// their folders (as the API has them, without nginx's /api)
export const tokenAllowedFor = (path: string): boolean => (
  /^\/(notes|note-folders)(\/|$)/.test(path)
);

// How long after a token was last used it's noted again
export const TOKEN_USE_NOTED_MS = 60_000;

// A token's name, as sent: on one line, neither empty nor too long
export const tokenNameOf = (raw: unknown): { name: string } | { error: string } => {
  const b    = (typeof raw === 'object' && raw !== null ? raw : {}) as Record<string, unknown>;
  const name = typeof b['name'] === 'string' ? b['name'].replace(/\s+/g, ' ').trim() : '';

  if (name.length === 0) {
    return { error: 'Name the token first (where it\'s used)' };
  }
  else if (name.length > MAX_TOKEN_NAME_LENGTH) {
    return { error: `A token's name can be at most ${ MAX_TOKEN_NAME_LENGTH } characters` };
  }
  else {
    return { name };
  }
};
