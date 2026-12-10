import { describe, expect, it } from '@jest/globals';
import { bookSuggestionOf, suggestionEmail } from './book_suggestions.ts';

describe('bookSuggestionOf', () => {
  it('takes a title and author, and a url, name and email if given', () => {
    expect(bookSuggestionOf({ title: ' The Ancient City ', author: 'Fustel de Coulanges', url: '' }))
      .toEqual({ title: 'The Ancient City', author: 'Fustel de Coulanges', url: '', name: '', email: '' });
    expect(bookSuggestionOf({ title: 'X', author: 'Y', url: 'https://archive.org/details/x', email: 'a@b.org' }))
      .toEqual({ title: 'X', author: 'Y', url: 'https://archive.org/details/x', name: '', email: 'a@b.org' });
  });

  it('refuses a form without a title or author, or with a url or email that isn\'t one', () => {
    expect(bookSuggestionOf({ author: 'Y' })).toEqual({ error: 'Give the book\'s title' });
    expect(bookSuggestionOf({ title: 'X' })).toEqual({ error: 'Give the book\'s author' });
    expect(bookSuggestionOf({ title: 'X', author: 'Y', url: 'javascript:alert(1)' })).toHaveProperty('error');
    expect(bookSuggestionOf({ title: 'X', author: 'Y', email: 'nobody' })).toHaveProperty('error');
  });
});

describe('suggestionEmail', () => {
  it('names the book, where it is, and who suggested it', () => {
    const email = suggestionEmail({ title: 'X', author: 'Y', url: '', name: 'Ann', email: '' }, '7');

    expect(email.subject).toBe('Tela Lucis: book suggested: X');
    expect(email.text).toContain('Where: (not given)');
    expect(email.text).toContain('Suggested by: Ann (no email given)');
    expect(email.text).toContain('book_suggestions.id): 7');
  });
});
