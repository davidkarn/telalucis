// A book a reader suggests the library add (POST /book-suggestions, see
// api/book_suggestions.controller.ts): its title, author and where it may
// be found, kept as a suggestion and sent by email to the site's owner, as
// the contact form's messages are (see core/contact.ts). Pure functions:
// reading the form, and the email made of it.

export const MAX_TITLE_LENGTH = 500;
export const MAX_AUTHOR_LENGTH = 300;
export const MAX_URL_LENGTH = 2000;
export const MAX_NAME_LENGTH = 200;
export const MAX_EMAIL_LENGTH = 320;

export type BookSuggestion = { title: string, author: string, url: string, name: string, email: string };

const EMAIL = /^[^\s@<>()",;]+@[^\s@<>()",;]+\.[^\s@<>()",;]+$/;

const text = (raw: unknown): string => (typeof raw === 'string' ? raw.trim() : '');

const isWebUrl = (url: string): boolean => {
  try {
    return ['http:', 'https:'].includes(new URL(url).protocol);
  }
  catch {
    return false;
  }
};

// The form as sent: its fields trimmed and checked (a title, an author; a
// url, name and email only if given); an error for what's wrong. A form
// whose hidden field is filled in is spam (see isSpam in core/contact.ts).
export const bookSuggestionOf = (body: unknown): BookSuggestion | { error: string } => {
  const form   = (typeof body === 'object' && body !== null ? body : {}) as Record<string, unknown>;
  const title  = text(form['title']);
  const author = text(form['author']);
  const url    = text(form['url']);
  const name   = text(form['name']);
  const email  = text(form['email']);

  if (title.length === 0) {
    return { error: 'Give the book\'s title' };
  }
  else if (title.length > MAX_TITLE_LENGTH) {
    return { error: `A title can be at most ${ MAX_TITLE_LENGTH } characters` };
  }
  else if (author.length === 0) {
    return { error: 'Give the book\'s author' };
  }
  else if (author.length > MAX_AUTHOR_LENGTH) {
    return { error: `An author can be at most ${ MAX_AUTHOR_LENGTH } characters` };
  }
  else if (url.length > 0 && (url.length > MAX_URL_LENGTH || !isWebUrl(url))) {
    return { error: 'Give a web address (http:// or https://) for the book, or none' };
  }
  else if (name.length > MAX_NAME_LENGTH) {
    return { error: `A name can be at most ${ MAX_NAME_LENGTH } characters` };
  }
  else if (email.length > 0 && (!EMAIL.test(email) || email.length > MAX_EMAIL_LENGTH)) {
    return { error: 'Give an email address we can reply to, or none' };
  }
  else {
    return { title, author, url, name, email };
  }
};

// The email the suggestion is sent as: its subject and plain text, with the
// suggestion's id, to find it by
export const suggestionEmail = (s: BookSuggestion, id: string): { subject: string, text: string } => ({
  subject: `Tela Lucis: book suggested: ${ s.title }`,
  text:    [
    `Title: ${ s.title }`,
    `Author: ${ s.author }`,
    `Where: ${ s.url.length > 0 ? s.url : '(not given)' }`,
    '',
    `Suggested by: ${ s.name.length > 0 ? s.name : '(no name given)' }`
      + `${ s.email.length > 0 ? ` <${ s.email }>` : ' (no email given)' }`,
    `Suggestion id (book_suggestions.id): ${ id }`,
  ].join('\n'),
});
