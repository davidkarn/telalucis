// John of St. Thomas's (João Poinsot's) Cursus Theologicus and Cursus
// Philosophicus in Vivès's edition (Paris, 1883-1886), OCR'd with surya a
// PDF at a time (../latin_pdfs/230_De_Ligorio_Alphonsus; corrected with
// correct-ocr --keep-forms), as three books: the Cursus Theologicus (Vivès's
// tomes I-IX, the tenth, of indexes, left out; tomes III-VII each in two
// PDFs, their pages numbered on from the first to the second), the Ars
// Logica (the Cursus Philosophicus's tome I) and the Naturalis Philosophia
// (tomes II-III). Of the Cursus Philosophicus there are two copies of each
// tome; the one OCR'd better is read (Cursus2, 4, 6: a fifth as many words
// corrected). Each book's pages are numbered as Vivès numbers them, cited
// with the tome ([volume 7, page 744], edition "Vivès"), and placed by the
// running heads and headings (see core/poinsot_pages.ts). Pure data.

export const POINSOT = 'John Poinsot';

export const POINSOT_DIR = '../latin_pdfs/230_De_Ligorio_Alphonsus';

export const VIVES = 'Vivès';

// How a book's pages are divided: the Cursus Theologicus by the Summa's part
// (given by the tome) and question and Poinsot's disputation and article;
// the Cursus Philosophicus by the part of the Logic or Natural Philosophy,
// question and article (and the Summulae's book and chapter), read from the
// running heads ("LOG. II P. Q. XXIII", "PHIL. NAT. III P. Q. X")
export type PoinsotScheme = 'theology' | 'philosophy';

// A PDF's scans of a tome: its surya results folder, the tome, its scans
// from its first page of text to its last (before its index); for the
// Cursus Theologicus, the Summa's part its questions are of (I = 1, I-II =
// 2, II-II = 3, III = 4)
export type PoinsotRun = { results: string, tome: number, firstScan: number, lastScan: number, part?: number };

export type PoinsotWork = {
  id: string, title: string, scheme: PoinsotScheme, url: string, runs: PoinsotRun[],
};

const theology = (file: string) => `[e2]Poinsot[1637-44]-CursusTheologicus_${ file }`;

export const POINSOT_WORKS: PoinsotWork[] = [
  {
    id:     'poinsot-cursus-theologicus',
    title:  'Cursus Theologicus',
    scheme: 'theology',
    url:    'https://lyceum.institute/news-and-announcements/2023/07/14/john-poinsot-cursus-theologicus',
    runs:   [
      { results: theology('1'), tome: 1, firstScan: 10, lastScan: 704, part: 1 },
      { results: theology('2'), tome: 2, firstScan: 5, lastScan: 802, part: 1 },
      { results: '[e]Poinsot[1637-44]-CursusTheologicus_3-1', tome: 3, firstScan: 5, lastScan: 504, part: 1 },
      { results: '[e]Poinsot[1637-44]-CursusTheologicus_3-2', tome: 3, firstScan: 5, lastScan: 424, part: 1 },
      { results: theology('4-1'), tome: 4, firstScan: 5, lastScan: 562, part: 1 },
      { results: theology('4-2'), tome: 4, firstScan: 5, lastScan: 506, part: 1 },
      { results: theology('5-1'), tome: 5, firstScan: 5, lastScan: 462, part: 2 },
      { results: theology('5-2'), tome: 5, firstScan: 5, lastScan: 434, part: 2 },
      { results: theology('6-1'), tome: 6, firstScan: 5, lastScan: 575, part: 2 },
      { results: theology('6-2'), tome: 6, firstScan: 5, lastScan: 366, part: 2 },
      { results: theology('7-1'), tome: 7, firstScan: 5, lastScan: 515, part: 3 },
      { results: theology('7-2'), tome: 7, firstScan: 5, lastScan: 466, part: 3 },
      { results: theology('8'), tome: 8, firstScan: 5, lastScan: 712, part: 4 },
      { results: theology('9'), tome: 9, firstScan: 5, lastScan: 708, part: 4 },
    ],
  },
  {
    id:     'poinsot-ars-logica',
    title:  'Cursus Philosophicus Thomisticus: Ars Logica',
    scheme: 'philosophy',
    url:    'https://archive.org/details/CursusPhilosophicusThomisticus',
    runs:   [{ results: 'Cursus2philosophicus Thomisticus (t', tome: 1, firstScan: 13, lastScan: 756 }],
  },
  {
    id:     'poinsot-naturalis-philosophia',
    title:  'Cursus Philosophicus Thomisticus: Naturalis Philosophia',
    scheme: 'philosophy',
    url:    'https://archive.org/details/CursusPhilosophicusThomisticus',
    runs:   [
      { results: 'Cursus4philosophicus Thomisticus (t', tome: 2, firstScan: 14, lastScan: 684 },
      { results: 'Cursus6philosophicus Thomisticus (t', tome: 3, firstScan: 15, lastScan: 598 },
    ],
  },
];
