// How a book is laid out, worked out from its pages, how they're cited
// (book_pages_to_citations) and its parts' proper names (book_part_names): its
// volumes, each with its name when it has one, and its table of contents
// (without its lists of single pages or paragraphs: see
// withoutPageAndParagraphLists). Stored (book_layouts, model/book_layouts.ts)
// rather than worked out each time the book is opened. Pure functions; the
// model reads the rows.
import { partNamer, type PartName } from './book_part_names.ts';
import { contentsOf, withoutPageAndParagraphLists, type ContentsEntry } from './contents.ts';
import type { CitationPart } from './summa_thml.ts';
import { volumesOf, type Volume } from './volumes.ts';

// label: the volume's proper name ("Prima Pars"), when its part has one
export type LabelledVolume = Volume & { label?: string };

export type BookLayout = { volumes: LabelledVolume[], contents: ContentsEntry[] };

// The version of what bookLayoutOf makes: one more each time it changes (in it, or in volumesOf,
// contentsOf or withoutPageAndParagraphLists), so stored layouts made before are made again
// (model/book_layouts.ts). 2: without the lists of single pages; 3: of paragraphs.
export const LAYOUT_VERSION = 3;

// The layout of a book with these pages (in page order), the citation parts of
// its cited pages (in page order) and these part names
export const bookLayoutOf = (
  pages: { pageNumber: number, printedPageNumber: string }[],
  cited: { pageId: number, parts: CitationPart[] }[],
  partNames: PartName[],
): BookLayout => {
  const nameOf  = partNamer(partNames);
  const volumes = volumesOf(pages.map((p) => p.pageNumber), cited).map((v): LabelledVolume => {
    const label = nameOf([{ type: v.partType, value: v.partValue }]);
    return label === undefined ? v : { ...v, label };
  });
  const printed = new Map(pages.map((p) => [p.pageNumber, p.printedPageNumber]));

  const contents = withoutPageAndParagraphLists(contentsOf(cited, printed, nameOf));

  return { volumes, contents };
};
