// Counting the pages of books readers open, for analytics, without knowing
// who they are (see migrations/0039_create_page_views.ts). A visitor is known
// only by visitorId: a keyed hash of their IP address and user agent with the
// day's salt, a random value deleted once its day is over. So the same
// visitor has the same id all day, and is counted once in a day's visitors,
// but has another the next day, and the id can't be turned back into an IP
// address (the salt being gone, there's nothing to try addresses against).
// Only signed-in readers' views are counted; not bots', nor those of readers
// whose browsers ask not to be tracked (Do Not Track, Global Privacy
// Control). Pure functions;
// api/page_views.controller.ts records the views.
import { createHmac, randomBytes } from 'node:crypto';

// The visitor id's length, in hex digits: 64 bits, enough that two visitors
// of a day sharing one is unlikely even among millions
const VISITOR_ID_LENGTH = 16;

// The day a time is in, UTC: "2026-11-28"
export const dayOf = (now: Date): string => now.toISOString().slice(0, 10);

// A new day's salt
export const newSalt = (): string => randomBytes(32).toString('hex');

export const visitorId = (salt: string, ip: string, userAgent: string): string => (
  createHmac('sha256', salt).update(`${ ip }\n${ userAgent }`).digest('hex').slice(0, VISITOR_ID_LENGTH)
);

type Headers = Record<string, string | string[] | undefined>;

const header = (headers: Headers, name: string): string => {
  const value = headers[name];
  return (Array.isArray(value) ? value[0] : value)?.trim() ?? '';
};

// The visitor's IP address: X-Real-IP, which nginx sets to the address the
// request came from (docker/nginx.conf), else the connection's (the API
// reached directly, in development)
export const clientIp = (headers: Headers, remoteAddress: string | undefined): string => {
  const real = header(headers, 'x-real-ip');
  return real.length > 0 ? real : remoteAddress ?? '';
};

// User agents of crawlers, link previewers and scripts, which aren't counted.
// Most crawlers don't run the app's script and so never report a view; those
// that do say what they are.
const BOT = /bot|crawl|spider|slurp|preview|fetch|scrape|headless|lighthouse|python|curl|wget|java\/|go-http|axios|node-fetch/i;

// Whether a view with these headers is counted: a signed-in reader's, not a
// bot's (nor one with no user agent), and not from a browser asking not to
// be tracked
export const isCounted = (headers: Headers, signedIn: boolean): boolean => {
  const userAgent = header(headers, 'user-agent');

  return signedIn && userAgent.length > 0 && !BOT.test(userAgent)
    && header(headers, 'dnt') !== '1' && header(headers, 'sec-gpc') !== '1';
};

// A view the app reports: the book and the page shown
export type ReportedView = { bookId: string, pageNumber: number };

// The view reported in a request's body, or why it isn't one
export const reportedView = (body: unknown): ReportedView | { error: string } => {
  const given      = typeof body === 'object' && body !== null ? body as Record<string, unknown> : {};
  const bookId     = typeof given.bookId === 'string' ? given.bookId.trim() : '';
  const pageNumber = given.pageNumber;

  if (bookId.length === 0 || bookId.length > 300) {
    return { error: 'bookId must be a book\'s id' };
  }
  else if (typeof pageNumber !== 'number' || !Number.isInteger(pageNumber) || pageNumber < 1
    || pageNumber > 1_000_000) {
    return { error: 'pageNumber must be a whole number, 1 or more' };
  }
  else {
    return { bookId, pageNumber };
  }
};
