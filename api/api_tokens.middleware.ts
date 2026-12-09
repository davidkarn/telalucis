// Readers' personal tokens (see core/api_tokens.ts), sent by an app of theirs
// as "Authorization: Bearer <token>": the reader it's of is the request's
// (req.user, as a session's would be), for their notes and folders only (any
// other path: 403). A token that isn't one: 401, signed in or not. Without
// one, a request is as its session has it (api/sessions.ts).
import type { NestExpressApplication } from '@nestjs/platform-express';
import type { NextFunction, Request, Response } from 'express';
import type { Kysely } from 'kysely';
import { bearerTokenOf, tokenAllowedFor, tokenHashOf } from '../core/api_tokens.ts';
import { ApiTokenQueries } from '../model/api_tokens.ts';
import { DB } from './database.module.ts';
import type { Database } from './database.ts';

const refuse = (res: Response, status: 401 | 403, message: string) => {
  res.status(status).set('WWW-Authenticate', 'Bearer').json({ statusCode: status, message });
};

export const configureApiTokens = (app: NestExpressApplication) => {
  const db = app.get<Kysely<Database>>(DB);

  app.use((req: Request, res: Response, next: NextFunction) => {
    const token = bearerTokenOf(req.headers.authorization);

    if (token === null) {
      next();
    }
    else if (token === undefined) {
      refuse(res, 401, 'Not a token');
    }
    else if (!tokenAllowedFor(req.path)) {
      refuse(res, 403, 'A token is only good for notes');
    }
    else {
      ApiTokenQueries.findTokenUser(db, tokenHashOf(token)).then((user) => {
        if (user === undefined) {
          refuse(res, 401, 'No such token (it may have been deleted)');
        }
        else {
          req.user = user;
          next();
        }
      }, next);
    }
  });
};
