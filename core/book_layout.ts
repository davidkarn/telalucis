// How a book is laid out, worked out from its pages, how they're cited
// (book_pages_to_citations), its parts' proper names (book_part_names) and its
// headings: its volumes, each with its name when it has one, its table of
// contents (without its lists of single pages or paragraphs: see
// withoutPageAndParagraphLists), and its reading sections (see
// core/reading_sections.ts). Stored (book_layouts, model/book_layouts.ts)
// rather than worked out each time the book is opened. Pure functions; the
// model reads the rows.
import { partNamer, type PartName } from './book_part_names.ts';
import { contentsOf, withoutPageAndParagraphLists, type ContentsEntry } from './contents.ts';
import {
  readingSectionsOf, type ReadingSection, type SectionHeading, type SectionPage,
} from './reading_sections.ts';
import type { CitationPart } from './summa_thml.ts';
import { volumesOf, type Volume } from './volumes.ts';

// label: the volume's proper name ("Prima Pars"), when its part has one
export type LabelledVolume = Volume & { label?: string };

export type BookLayout = { volumes: LabelledVolume[], contents: ContentsEntry[], sections: ReadingSection[] };

// The version of what bookLayoutOf makes: one more each time it changes (in it, or in volumesOf,
// contentsOf or withoutPageAndParagraphLists), so stored layouts made before are made again
// (model/book_layouts.ts). 2: without the lists of single pages; 3: of paragraphs; 4: with
// reading sections; 5: with where in their first and last pages sections start and end.
export const LAYOUT_VERSION = 5;

// The layout of a book with these pages (in page order, with their text's
// lengths: those not given counting as short), the citation parts of its cited
// pages (in page order), these part names and these headings (its
// SectionHeader blocks, in reading order)
export const bookLayoutOf = (
  pages: (Pick<SectionPage, 'pageNumber'> & Partial<SectionPage> & { printedPageNumber: string })[],
  cited: { pageId: number, parts: CitationPart[] }[],
  partNames: PartName[],
  headings: SectionHeading[] = [],
): BookLayout => {
  const nameOf  = partNamer(partNames);
  const volumes = volumesOf(pages.map((p) => p.pageNumber), cited).map((v): LabelledVolume => {
    const label = nameOf([{ type: v.partType, value: v.partValue }]);
    return label === undefined ? v : { ...v, label };
  });
  const printed = new Map(pages.map((p) => [p.pageNumber, p.printedPageNumber]));

  const contents = withoutPageAndParagraphLists(contentsOf(cited, printed, nameOf));
  const sections = readingSectionsOf(
    pages.map((p) => ({ pageNumber: p.pageNumber, textLength: p.textLength ?? 0 })),
    contents, cited, headings, volumes.flatMap((v) => v.pageIds.slice(0, 1)),
  );

  return { volumes, contents, sections };
};
