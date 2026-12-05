// A reader's notes on pages of the library (see pages/notes.ts and
// components/note_selection.ts). Pure functions.

// The longest quote a note keeps (MAX_QUOTE_LENGTH in the API's core/notes.ts)
export const MAX_QUOTE_LENGTH = 10_000;

// Where a note's page is: its printed page number, else (none, or a running
// head taken for one: "QUAESTIONES DISPUTATAE DE ANIMA") its scan's page
export const pagePlace = (p: { printedPageNumber: string, pageNumber: number }): string => {
  const printed = p.printedPageNumber.trim();

  if (/^\d+$/.test(printed)) {
    return `Page ${printed}`;
  }
  else if (printed.length === 0 || printed.length > 24 || /^[^a-z]*[A-Z]{4}[^a-z]*$/.test(printed)) {
    return `Scan page ${p.pageNumber}`;
  }
  else {
    return printed;
  }
};

// Text selected on a page, as it's quoted: its lines' spacing made plain, a
// blank line kept between paragraphs (as the API keeps it)
export const selectedQuote = (text: string): string => (
  text
    .replace(/\r\n?/g, '\n')
    .split(/\n\s*\n/)
    .map((para) => para.replace(/\s+/g, ' ').trim())
    .filter((para) => para.length > 0)
    .join('\n\n')
);
