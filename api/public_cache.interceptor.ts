// Answers the same for every reader, let shared caches (Cloudflare) keep for
// an hour, and serve for a day after while fetching them again; a reader's
// browser for a minute. After an import or a change of a book's copyright
// status, readers may be shown what was there for up to an hour, unless
// Cloudflare's cache is purged. Set only on an answer that succeeded, so an
// error isn't kept. Cloudflare keeps /api answers only under a cache rule
// making them eligible; without one, this changes only browsers' caching.
import { Injectable, type CallHandler, type ExecutionContext, type NestInterceptor } from '@nestjs/common';
import type { Response } from 'express';
import { tap, type Observable } from 'rxjs';

export const PUBLIC_CACHE_CONTROL = 'public, max-age=60, s-maxage=3600, stale-while-revalidate=86400';

@Injectable()
export class PublicCacheInterceptor implements NestInterceptor {
  intercept(context: ExecutionContext, next: CallHandler): Observable<unknown> {
    return next.handle().pipe(tap(() => {
      context.switchToHttp().getResponse<Response>().setHeader('Cache-Control', PUBLIC_CACHE_CONTROL);
    }));
  }
}
