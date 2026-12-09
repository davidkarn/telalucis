import { describe, expect, it } from '@jest/globals';
import {
  bearerTokenOf, MAX_TOKEN_NAME_LENGTH, tokenAllowedFor, tokenHashOf, tokenNameOf, tokenOf,
} from './api_tokens.ts';

describe('tokenOf', () => {
  it('makes a token of random bytes, prefixed', () => {
    const token = tokenOf(Buffer.alloc(32, 7));
    expect(token).toMatch(/^tl_[A-Za-z0-9_-]{43}$/);
    expect(tokenHashOf(token)).toMatch(/^[0-9a-f]{64}$/);
    expect(tokenHashOf(token)).not.toBe(tokenHashOf(tokenOf(Buffer.alloc(32, 8))));
  });
});

describe('bearerTokenOf', () => {
  it('reads the token sent', () => {
    expect(bearerTokenOf('Bearer tl_abc')).toBe('tl_abc');
    expect(bearerTokenOf('bearer  tl_abc ')).toBe('tl_abc');
  });

  it('gives null for no header, undefined for one that isn\'t ours', () => {
    expect(bearerTokenOf(undefined)).toBeNull();
    expect(bearerTokenOf('')).toBeNull();
    expect(bearerTokenOf('Basic dXNlcjpwYXNz')).toBeUndefined();
    expect(bearerTokenOf('Bearer abc')).toBeUndefined();
    expect(bearerTokenOf('Bearer tl_a tl_b')).toBeUndefined();
    expect(bearerTokenOf(`Bearer tl_${ 'a'.repeat(300) }`)).toBeUndefined();
  });
});

describe('tokenAllowedFor', () => {
  it('lets a token reach notes and folders only', () => {
    ['/notes', '/notes/changes', '/notes/5/assets', '/note-folders', '/note-folders/3']
      .forEach((p) => expect(tokenAllowedFor(p)).toBe(true));
    ['/api-tokens', '/auth/me', '/admin/users', '/notesx', '/chats', '/']
      .forEach((p) => expect(tokenAllowedFor(p)).toBe(false));
  });
});

describe('tokenNameOf', () => {
  it('takes a name on one line, neither empty nor too long', () => {
    expect(tokenNameOf({ name: '  My\nvault ' })).toEqual({ name: 'My vault' });
    expect(tokenNameOf({ name: ' ' })).toHaveProperty('error');
    expect(tokenNameOf({})).toHaveProperty('error');
    expect(tokenNameOf({ name: 'x'.repeat(MAX_TOKEN_NAME_LENGTH + 1) })).toHaveProperty('error');
  });
});
