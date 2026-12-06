// The contact page (pages/contact.ts), at CONTACT_PATH; and a report of an
// error on a book's page, from text selected on it (see
// components/note_selection.ts), handed to it in the route's state: the
// words quoted, the book and the page
export const CONTACT_PATH = '/contact';

export type ReportDraft = {
  quote: string, bookId: string, bookTitle: string, pageNumber: number, printedPageNumber: string,
};

// A route state's report, when it has one
export const reportOf = (state: unknown): ReportDraft | null => {
  const r = (state as { report?: Partial<ReportDraft> } | null)?.report;
  return r !== undefined && typeof r.bookId === 'string' && typeof r.pageNumber === 'number'
    ? {
      quote:             r.quote ?? '',
      bookId:            r.bookId,
      bookTitle:         r.bookTitle ?? r.bookId,
      pageNumber:        r.pageNumber,
      printedPageNumber: r.printedPageNumber ?? '',
    }
    : null;
};
