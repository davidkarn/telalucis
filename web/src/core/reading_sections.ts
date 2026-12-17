// Reading a book a section at a time (its reading sections: see the API's
// core/reading_sections.ts) or a page at a time, as the reader chooses: which
// section a page is read in, and what a section is called.
import type { ReadingSection } from '../api';

export type ReadingMode = 'pages' | 'sections';

const MODE_KEY = 'reading-mode';

// The way the reader last chose to read, by page when they haven't (or it
// can't be kept)
export const storedReadingMode = (): ReadingMode => {
  try {
    return localStorage.getItem(MODE_KEY) === 'sections' ? 'sections' : 'pages';
  }
  catch {
    return 'pages';
  }
};

export const storeReadingMode = (mode: ReadingMode): void => {
  try {
    localStorage.setItem(MODE_KEY, mode);
  }
  catch {
    // kept for this page only
  }
};

export const inSection = (section: ReadingSection | undefined, pageId: number): boolean => (
  section !== undefined && section.firstPageId <= pageId && pageId <= section.lastPageId
);

// The index of the section to read a page in: the one starting on it (a page
// where one section ends and the next starts is the next's first), else the
// one holding it, else the last before it (a page between sections, or past
// them); 0 for one before every section
export const sectionOfPage = (sections: ReadingSection[], pageId: number): number => {
  const starting = sections.findIndex((s) => s.firstPageId === pageId);
  const holding  = sections.findIndex((s) => inSection(s, pageId));
  const before   = sections.findLastIndex((s) => s.firstPageId <= pageId);

  if (starting >= 0) {
    return starting;
  }
  else if (holding >= 0) {
    return holding;
  }
  else {
    return Math.max(0, before);
  }
};

// What a section is called: its title ("Beginning" for what comes before the
// first), and for a part of one cut into parts, which ("Chapter 3 (2 of 4)")
export const sectionLabel = (section: ReadingSection): string => {
  const title = section.title.length > 0 ? section.title : 'Beginning';
  return section.part === undefined ? title : `${ title } (${ section.part.number } of ${ section.part.of })`;
};
