// The signed-in reader's personal tokens (see core/api_tokens.ts), for an app
// of theirs to sync their notes with: listed, made (the token shown then
// only) and deleted. Signed in with Google only: a token can't reach these
// (api/api_tokens.middleware.ts). Signed out: 401; another's: 404.
import { randomBytes } from 'node:crypto';
import {
  BadRequestException, Body, Controller, Delete, Get, HttpCode, Inject, NotFoundException, Param,
  Post, Req, UseGuards,
} from '@nestjs/common';
import type { Kysely } from 'kysely';
import type { Request } from 'express';
import { MAX_TOKENS, tokenHashOf, tokenNameOf, tokenOf } from '../core/api_tokens.ts';
import { idOf } from '../core/notes.ts';
import { ApiTokenActions, ApiTokenQueries } from '../model/api_tokens.ts';
import type { SessionUser } from '../model/users.ts';
import { DB } from './database.module.ts';
import type { Database } from './database.ts';
import { SignedInGuard } from './signed_in.guard.ts';

// the signed-in reader's id (SignedInGuard let them through)
const userIdOf = (req: Request): string => (req.user as SessionUser).id;

@Controller('api-tokens')
@UseGuards(SignedInGuard)
export class ApiTokensController {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {}

  @Get()
  async list(@Req() req: Request) {
    return { items: await ApiTokenQueries.findTokens(this.db, userIdOf(req)) };
  }

  // A new token, named for where it's used: { token, ...ApiToken }, the
  // token shown this once
  @Post()
  async create(@Req() req: Request, @Body() body: unknown) {
    const userId = userIdOf(req);
    const named  = tokenNameOf(body);

    if ('error' in named) {
      throw new BadRequestException(named.error);
    }
    else if (await ApiTokenQueries.countTokens(this.db, userId) >= MAX_TOKENS) {
      throw new BadRequestException(`At most ${ MAX_TOKENS } tokens: delete one first`);
    }
    else {
      const token = tokenOf(randomBytes(32));
      return { token, ...await ApiTokenActions.createToken(this.db, userId, named.name, tokenHashOf(token)) };
    }
  }

  @Delete(':tokenId')
  @HttpCode(204)
  async delete(@Req() req: Request, @Param('tokenId') id: string) {
    const tokenId = idOf(id);

    if (tokenId === undefined || !await ApiTokenActions.deleteToken(this.db, userIdOf(req), tokenId)) {
      throw new NotFoundException('No such token');
    }
  }
}
