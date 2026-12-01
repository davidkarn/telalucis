// St. Albert the Great's works in Borgnet's edition (B. Alberti Magni Opera
// Omnia, Paris, Vivès, 1890-1899, 38 volumes), OCR'd with surya a volume at
// a time (../latin_pdfs/225_Albertus_Magnus; corrected with correct-ocr, and
// the notes in their margins read again with ../ocr_margin_notes.py),
// imported each a book of its own as St. Bonaventure's are (see
// core/quaracchi_works.ts and cli/commands/import_quaracchi.command.ts,
// --edition borgnet), their pages numbered as the edition numbers them, so
// that citations of it by volume and page ("ed. Borgnet XXV, 30") find them.
//
// So far the Commentary on the Sentences (vols. XXV-XXX), a volume a book:
// the first and fourth books are two volumes each, each numbered from page
// 1. Each runs from its prologue (or first distinction) to its last page of
// text, without the indexes after (its contents are read from its places). The volumes on archive.org are another copy, scanned with a few
// more pages before the text (archiveOffset). Pure data.
import type { QuaracchiWork } from './quaracchi_works.ts';

export const ALBERT = 'Albertus, Magnus, Saint, 1193?-1280';

// A volume's surya results folder (and PDF name), in ALBERT_DIR's results
export const borgnetVolume = (volume: number): string => (
  `1193-1280,_Albertus_Magnus,_Opera_Omnia_(Borgnetio_Accurante)_Vol_${ String(volume).padStart(2, '0') },_LT`
);

export const ALBERT_DIR = '../latin_pdfs/225_Albertus_Magnus';

const ROMAN = ['I', 'II', 'III', 'IV'];

// A volume of the Commentary on the Sentences: its book, the distinctions it
// has, its scans (in runs, numbered on from one to the next but for a page
// missing between), its last page, and how many more scans the copy on
// archive.org has before one of them
const sentencesVolume = (v: {
  volume: number, book: number, distinctions: [number, number], scans: [number, number][], lastPage: number,
  archiveOffset: number,
}): QuaracchiWork => ({
  id:        `albert-in-${ ROMAN[v.book - 1]!.toLowerCase() }-sententiarum-${ v.distinctions[0] }-${ v.distinctions[1] }`,
  title:     `Commentarii in ${ ROMAN[v.book - 1] } Sententiarum (Dist. ${ v.distinctions[0] }-${ v.distinctions[1] })`,
  author:    ALBERT,
  volume:    v.volume,
  scans:     v.scans.map(([firstScan, lastScan]) => ({
    results:       borgnetVolume(v.volume),
    archive:       `operaomniaexedit${ v.volume }albe`,
    firstScan,
    lastScan,
    archiveOffset: v.archiveOffset,
  })),
  numbering: 'arabic',
  pages:     [1, v.lastPage],
  places:    { kind: 'borgnet-sentences', book: v.book },
});

export const ALBERT_WORKS: QuaracchiWork[] = [
  // its page 4 isn't among the scans
  sentencesVolume({
    volume: 25, book: 1, distinctions: [1, 25], scans: [[4, 6], [7, 640]], lastPage: 638, archiveOffset: 6,
  }),
  // scans 332, 361 and 376 are those before them again
  sentencesVolume({
    volume: 26, book: 1, distinctions: [26, 48], scans: [[4, 331], [333, 360], [362, 375], [377, 487]],
    lastPage: 481, archiveOffset: 5,
  }),
  // its page 4 isn't among the scans
  sentencesVolume({
    volume: 27, book: 2, distinctions: [1, 44], scans: [[4, 6], [7, 696]], lastPage: 694, archiveOffset: 6,
  }),
  sentencesVolume({ volume: 28, book: 3, distinctions: [1, 40], scans: [[4, 756]], lastPage: 753, archiveOffset: 5 }),
  sentencesVolume({ volume: 29, book: 4, distinctions: [1, 22], scans: [[4, 904]], lastPage: 901, archiveOffset: 5 }),
  sentencesVolume({ volume: 30, book: 4, distinctions: [23, 50], scans: [[4, 703]], lastPage: 700, archiveOffset: 5 }),
];
