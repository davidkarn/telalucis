// Downloading a book's PDF (from archive.org) for OCR
import fs from 'node:fs/promises';
import { createWriteStream } from 'node:fs';
import { Readable } from 'node:stream';
import { pipeline } from 'node:stream/promises';
import { setTimeout as sleep } from 'node:timers/promises';
import type { ReadableStream } from 'node:stream/web';

// How many times a download that failed for now is tried again, and how long
// before each try, longer each time
const RETRIES        = 4;
const RETRY_DELAY_MS = 5000;

// A download the server refused, with its HTTP status
class DownloadError extends Error {
  constructor(readonly status: number, url: string) {
    super(`download failed: ${ status } ${ url }`);
  }
}

// Whether trying again may work: the server failed or is busy (archive.org
// sends each try to one of several mirrors, some of them down at times), or
// the connection did (fetch's TypeError, while downloading too). Not when the
// file is missing or restricted (404, 403), isn't a PDF, or can't be saved.
const mayWorkLater = (e: unknown): boolean => (
  e instanceof DownloadError
    ? e.status >= 500 || e.status === 408 || e.status === 429
    : (e as Error | undefined)?.name === 'TypeError'
);

// Download url to dest, trying again when it fails for now. Throws when the
// last try fails, or what comes back isn't a PDF.
export const downloadPdf = async(
  url: string, dest: string, retryDelayMs = RETRY_DELAY_MS,
): Promise<void> => {
  for (let attempt = 1; ; attempt++) {
    try {
      return await downloadOnce(url, dest);
    }
    catch (e) {
      if (attempt > RETRIES || !mayWorkLater(e)) {
        throw e;
      }
      else {
        console.warn(`${ (e as Error).message }: trying again (${ attempt } of ${ RETRIES }): ${ url }`);
        await sleep(attempt * retryDelayMs);
        continue;
      }
    }
  }
};

// Through dest + ".part", so a failed download leaves nothing at dest
const downloadOnce = async(url: string, dest: string) => {
  const res = await fetch(url, { headers: { 'User-Agent': 'references-citation-linker/1.0' } });

  if (!res.ok || !res.body) {
    throw new DownloadError(res.status, url);
  }
  else {
    const part = dest + '.part';
    try {
      await pipeline(Readable.fromWeb(res.body as ReadableStream<Uint8Array>), createWriteStream(part));

      const file  = await fs.open(part);
      const magic = Buffer.alloc(5);
      await file.read(magic, 0, 5, 0);
      await file.close();

      if (magic.toString('latin1') !== '%PDF-') {
        throw new Error(`not a PDF: ${ url }`);
      }
      else {
        await fs.rename(part, dest);
      }
    }
    catch (e) {
      await fs.rm(part, { force: true });
      throw e;
    }
  }
};
