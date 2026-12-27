// Downloading a book's PDF (from archive.org) for OCR, and checking that it can
// be, before the book is queued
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

const USER_AGENT = 'references-citation-linker/1.0';

// What every PDF starts with
const PDF_MAGIC = '%PDF-';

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

// Run attempt on url, trying again when it fails for now. Throws when the last
// try fails.
const withRetries = async(
  url: string, retryDelayMs: number, attempt: () => Promise<void>,
): Promise<void> => {
  for (let tries = 1; ; tries++) {
    try {
      return await attempt();
    }
    catch (e) {
      if (tries > RETRIES || !mayWorkLater(e)) {
        throw e;
      }
      else {
        console.warn(`${ (e as Error).message }: trying again (${ tries } of ${ RETRIES }): ${ url }`);
        await sleep(tries * retryDelayMs);
        continue;
      }
    }
  }
};

// Download url to dest, trying again when it fails for now. Throws when the
// last try fails, or what comes back isn't a PDF.
export const downloadPdf = (
  url: string, dest: string, retryDelayMs = RETRY_DELAY_MS,
): Promise<void> => (
  withRetries(url, retryDelayMs, () => downloadOnce(url, dest))
);

// Check that url can be downloaded and is a PDF, reading only its start and
// saving nothing. Tries again, and throws, as downloadPdf does.
export const checkPdf = (url: string, retryDelayMs = RETRY_DELAY_MS): Promise<void> => (
  withRetries(url, retryDelayMs, () => checkOnce(url))
);

const checkOnce = async(url: string) => {
  const res = await fetch(url, {
    headers: { 'User-Agent': USER_AGENT, Range: `bytes=0-${ PDF_MAGIC.length - 1 }` },
  });

  if (!res.ok || !res.body) {
    await res.body?.cancel();
    throw new DownloadError(res.status, url);
  }
  else {
    // leaving the loop cancels the rest, for a server that ignores Range and
    // sends the whole file
    let start = Buffer.alloc(0);
    for await (const chunk of res.body as ReadableStream<Uint8Array>) {
      start = Buffer.concat([start, chunk]);
      if (start.length >= PDF_MAGIC.length) {
        break;
      }
    }

    if (!start.toString('latin1').startsWith(PDF_MAGIC)) {
      throw new Error(`not a PDF: ${ url }`);
    }
  }
};

// Through dest + ".part", so a failed download leaves nothing at dest
const downloadOnce = async(url: string, dest: string) => {
  const res = await fetch(url, { headers: { 'User-Agent': USER_AGENT } });

  if (!res.ok || !res.body) {
    throw new DownloadError(res.status, url);
  }
  else {
    const part = dest + '.part';
    try {
      await pipeline(Readable.fromWeb(res.body as ReadableStream<Uint8Array>), createWriteStream(part));

      const file  = await fs.open(part);
      const magic = Buffer.alloc(PDF_MAGIC.length);
      await file.read(magic, 0, PDF_MAGIC.length, 0);
      await file.close();

      if (magic.toString('latin1') !== PDF_MAGIC) {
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
