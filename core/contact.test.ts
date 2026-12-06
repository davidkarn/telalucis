import { describe, expect, it } from '@jest/globals';
import { contactAllowed, contactEmail, contactMessageOf, isSpam, pageUrl } from './contact.ts';

const form = { name: ' Anne ', email: 'anne@example.com', message: ' A typo on this page. ' };

describe('contactMessageOf', () => {
  it('reads the form, trimmed', () => {
    expect(contactMessageOf(form)).toEqual({ name: 'Anne', email: 'anne@example.com', message: 'A typo on this page.', report: null });
  });

  it('refuses what is missing or wrong', () => {
    expect(contactMessageOf({ ...form, name: '' })).toEqual({ error: 'Give your name' });
    expect(contactMessageOf({ ...form, email: 'anne' })).toEqual({ error: 'Give an email address we can reply to' });
    expect(contactMessageOf({ ...form, message: '  ' })).toEqual({ error: 'Write a message' });
    expect(contactMessageOf({ ...form, report: { quote: 'x', bookId: '', pageNumber: 3 } }))
      .toEqual({ error: 'The report doesn\'t say which page it\'s of' });
  });

  it('reads an error report', () => {
    expect(contactMessageOf({ ...form, report: { quote: ' Deus est ', bookId: 'summa-theologiae', pageNumber: '12' } }))
      .toMatchObject({ report: { quote: 'Deus est', bookId: 'summa-theologiae', pageNumber: 12 } });
  });
});

describe('isSpam and contactAllowed', () => {
  it('knows a robot by the hidden field', () => {
    expect(isSpam({ ...form, website: 'http://spam' })).toBe(true);
    expect(isSpam(form)).toBe(false);
  });

  it('lets an address send so many in the window', () => {
    const now = 10_000_000;
    expect(contactAllowed([now - 1000, now - 2000], now, 3, 60_000)).toEqual({ allowed: true, kept: [now - 1000, now - 2000] });
    expect(contactAllowed([now - 1000, now - 2000, now - 3000], now, 3, 60_000).allowed).toBe(false);
    // (those before the window forgotten)
    expect(contactAllowed([now - 120_000], now, 1, 60_000)).toEqual({ allowed: true, kept: [] });
  });
});

describe('contactEmail', () => {
  it('sends a message as it is', () => {
    const email = contactEmail({ name: 'Anne', email: 'anne@example.com', message: 'Hello', report: null }, null, 'https://telalucis.org');
    expect(email.subject).toBe('Tela Lucis: message from Anne');
    expect(email.text).toBe('From: Anne <anne@example.com>\n\nHello');
  });

  it('gives a report\'s quote, book, page, ids and address', () => {
    const email = contactEmail(
      { name: 'Anne', email: 'anne@example.com', message: 'Misread word', report: { quote: 'Deus est\nunus', bookId: 'summa-theologiae', pageNumber: 12 } },
      { title: 'Summa Theologiae', author: 'Thomas Aquinas', printedPageNumber: 'I q. 2' },
      'https://telalucis.org/',
    );
    expect(email.subject).toBe('Tela Lucis: error reported in Summa Theologiae');
    expect(email.text).toContain('Book: Summa Theologiae, Thomas Aquinas, page I q. 2');
    expect(email.text).toContain('Page: https://telalucis.org/books/summa-theologiae/pages/12');
    expect(email.text).toContain('Book id: summa-theologiae');
    expect(email.text).toContain('Page number (pages.page_number): 12');
    expect(email.text).toContain('> Deus est\n> unus');
  });

  it('makes a page\'s address', () => {
    expect(pageUrl('https://x.org', 'pl-41-13-de civitate', 5)).toBe('https://x.org/books/pl-41-13-de%20civitate/pages/5');
  });
});
