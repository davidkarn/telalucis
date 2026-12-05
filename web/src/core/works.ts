// A work's own page (pages/work.ts): its details, contents and the works it's
// linked to by their citations, at /works/<book id>; the reader is at /books/
// (see core/open_books.ts)
export const workPath = (bookId: string): string => `/works/${encodeURIComponent(bookId)}`;
