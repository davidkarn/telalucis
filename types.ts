export type Book = {
  id: string,
  title: string,
  author: string,
  url?: string, // url to internet archive
  pages: Page[]
}

export type Page = {
  pageNumber: number,
  printedPageNumber: string,
  blocks: PageBlock[],
}

export type PageBlock = {
  bbox: [number, number, number, number],
  label: "SectionHeader"|"Text"|"PageHeader"|"PageFooter"|"Footnote",
  html: string,
  citations: Citation[]
};

export type Citation = {
  source: {
    bookId: string,
    footnoteIdentifier: string,
    footnotePage: number,
  },
  referenceBookId: string|null,
  author: string,
  title: string,
  // the journal or other long-running collection the work is in, and the
  // issue of it cited (see footnotesPrompt); null or absent for none
  collection?: string | null,
  issue?: string | null,
  location: string,
  raw: string,
  /**
   * LocationsCited is a list of all locations.
   *
   * For example, "Bk II Vol IV ch 1-3, also Bk III Vol 1 ch 5, 8-9" would
   * parse to the locationsCited:
   *
   * [
   *  [
   *    {rawLabel: "Bk II", type: 'book', values: [2]},
   *    {rawLabel: "Vol IV", type: 'volume', values: [4]},
   *    {rawLabel: "ch 1-3", type: 'chapter', values: [1, 2, 3]},
   *  ],
   *  [
   *    {rawLabel: "Bk III", type: 'book', values: [3]},
   *    {rawLabel: "Vol 1", type: 'volume', values: [1]},
   *    {rawLabel: "ch 5, 8-9", type: 'chapter', values: [5, 8, 9]},
   *  ],
   * ]
   */
  locationsCited: CitationLocation[][]
};

export type CitationLocation = {
  rawLabel: string,
  type: (
      'page' | 'chapter' | 'book' | 'volume' | 'question' | 'article' | 'lecture'
     | 'position' | 'verse' | 'part' | 'bekker number' | 'line' | 'stephanus number'
     | 'objection' | 'sed contra' | 'respondeo' | 'ad' | 'distinction'
     // a book's prose sections and metres (poems), in works alternating them (Boethius)
     | 'prose' | 'metre'
     // a work's prologue and epilogue, and a manual of theology's theses
     | 'prologue' | 'thesis' | 'epilogue'
     // St. Bonaventure's doubts on the Master's text, collations and sermons
     | 'dubium' | 'collation' | 'sermon'
     // St. Albert's quaestiunculae (Commentary on the Sentences), and his
     // Summae's members and particulae, and his commentaries' treatises
     | 'quaestiuncula' | 'member' | 'particula' | 'treatise'
     // John of St. Thomas's disputations (Cursus Theologicus)
     | 'disputation'
     // the causes of Gratian's Decretum
     | 'cause'
     // Suárez's disputations' sections, and De gratia's prolegomena
     | 'section' | 'prolegomenon'
  ),
  values: number[]
};

export type QueuedBookImport = {
  importedBookId: number;
  author: string;
  title: string;
  archiveUrl: string;
  pdfUrl: string;
  status: 'pending'|'imported'|'inProgress';
}

export type SuryaBook = {
  [bookName: string]: SuryaPage[]
}

export type SuryaBlock = {
  polygon: [number, number][],
  confidence: number,
  label: "SectionHeader"|"Text"|"PageHeader"|"PageFooter"|"Footnote",
  raw_label: "Section-Header"|"Text"|"Page-Header"|"Page-Footer"|"Footnote",
  reading_order: number,
  html: string,
  skipped: boolean,
  error: boolean,
  bbox: [number, number, number, number]
};

export type SuryaPage = {
  blocks: SuryaBlock[],
  page: number,
  image_bbox: [number, number, number, number]
};
