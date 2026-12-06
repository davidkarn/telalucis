// The contact form (POST /contact, see api/contact.controller.ts): a reader's
// name, email and message, sent by email to the site's owner; and a report of
// an error on a book's page, from text selected on it: the words quoted, the
// book and page (with the book's title and the page's printed number, as the
// collection has them, and the page's address). Pure functions: reading the
// form, the limit on how often one may write, and the email made of it.

export const MAX_NAME_LENGTH    = 200;
export const MAX_EMAIL_LENGTH   = 320;
export const MAX_MESSAGE_LENGTH = 5000;
export const MAX_QUOTE_LENGTH   = 5000;

// How many messages may be sent from one address in a window of time
export const CONTACT_LIMIT     = 30;
export const CONTACT_WINDOW_MS = 60 * 60 * 1000;

// A report of an error on a page: the words selected on it, and where
export type ErrorReport = { quote: string, bookId: string, pageNumber: number };

export type ContactMessage = {
  name: string, email: string, message: string, report: ErrorReport | null,
};

const EMAIL = /^[^\s@<>()",;]+@[^\s@<>()",;]+\.[^\s@<>()",;]+$/;

const text = (raw: unknown): string => (typeof raw === 'string' ? raw.trim() : '');

// The form as sent: its fields trimmed and checked; a report when it has one
// (a book, a page and the words quoted); an error for what's wrong. A form
// whose hidden field ("website") is filled in was filled in by a robot:
// spam, refused without saying so (see isSpam)
export const contactMessageOf = (body: unknown): ContactMessage | { error: string } => {
  const form    = (typeof body === 'object' && body !== null ? body : {}) as Record<string, unknown>;
  const name    = text(form['name']);
  const email   = text(form['email']);
  const message = text(form['message']);
  const raw     = (typeof form['report'] === 'object' && form['report'] !== null ? form['report'] : null) as Record<string, unknown> | null;
  const quote   = raw === null ? '' : text(raw['quote']);
  const bookId  = raw === null ? '' : text(raw['bookId']);
  const page    = raw === null ? NaN : Number(raw['pageNumber']);

  if (name.length === 0) {
    return { error: 'Give your name' };
  }
  else if (name.length > MAX_NAME_LENGTH) {
    return { error: `A name can be at most ${ MAX_NAME_LENGTH } characters` };
  }
  else if (!EMAIL.test(email) || email.length > MAX_EMAIL_LENGTH) {
    return { error: 'Give an email address we can reply to' };
  }
  else if (message.length === 0) {
    return { error: 'Write a message' };
  }
  else if (message.length > MAX_MESSAGE_LENGTH) {
    return { error: `A message can be at most ${ MAX_MESSAGE_LENGTH } characters` };
  }
  else if (raw !== null && (bookId.length === 0 || !Number.isInteger(page) || page < 1)) {
    return { error: 'The report doesn\'t say which page it\'s of' };
  }
  else if (quote.length > MAX_QUOTE_LENGTH) {
    return { error: `The quoted text can be at most ${ MAX_QUOTE_LENGTH } characters` };
  }
  else {
    return { name, email, message, report: raw === null ? null : { quote, bookId, pageNumber: page } };
  }
};

// Whether the form's hidden field, which people don't see, was filled in
export const isSpam = (body: unknown): boolean => (
  typeof body === 'object' && body !== null && text((body as Record<string, unknown>)['website']).length > 0
);

// Whether one more message may be sent from an address that sent these
// (their times), now; and the times kept, those in the window
export const contactAllowed = (
  sent: number[], now: number, limit: number = CONTACT_LIMIT, windowMs: number = CONTACT_WINDOW_MS,
): { allowed: boolean, kept: number[] } => {
  const kept = sent.filter((t) => now - t < windowMs);
  return { allowed: kept.length < limit, kept };
};

// The reported page as the collection has it: its book's title and author,
// and its printed number; null for one it hasn't
export type ReportedPage = { title: string, author: string, printedPageNumber: string } | null;

// A page's address on the site (its reader at that page)
export const pageUrl = (siteUrl: string, bookId: string, pageNumber: number): string => (
  `${ siteUrl.replace(/\/+$/, '') }/books/${ encodeURIComponent(bookId) }/pages/${ pageNumber }`
);

// The email the message is sent as: its subject and plain text, the report's
// details (the quote, the book and page, their ids, the page's address)
// after the message
export const contactEmail = (
  m: ContactMessage, page: ReportedPage, siteUrl: string,
): { subject: string, text: string } => {
  const lines = [`From: ${ m.name } <${ m.email }>`, '', m.message];

  if (m.report === null) {
    return { subject: `Tela Lucis: message from ${ m.name }`, text: lines.join('\n') };
  }
  else {
    const r     = m.report;
    const where = page === null
      ? `${ r.bookId }, page ${ r.pageNumber } (not found in the collection)`
      : `${ page.title }${ page.author.length > 0 ? `, ${ page.author }` : '' }, page `
        + `${ page.printedPageNumber.length > 0 ? page.printedPageNumber : r.pageNumber }`;
    return {
      subject: `Tela Lucis: error reported in ${ page === null ? r.bookId : page.title }`,
      text:    [
        ...lines,
        '',
        '--- Reported error ---',
        `Book: ${ where }`,
        `Page: ${ pageUrl(siteUrl, r.bookId, r.pageNumber) }`,
        `Book id: ${ r.bookId }`,
        `Page number (pages.page_number): ${ r.pageNumber }`,
        ...(page === null ? [] : [`Printed page number: ${ page.printedPageNumber || '(none)' }`]),
        '',
        'Selected text:',
        r.quote.length > 0 ? r.quote.split('\n').map((l) => `> ${ l }`).join('\n') : '(none)',
      ].join('\n'),
    };
  }
};
