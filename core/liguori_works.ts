// St. Alphonsus Liguori's works in ../latin_pdfs/230_De_Ligorio_Alphonsus, OCR'd
// with surya a volume at a time (corrected with correct-ocr --keep-forms) and
// stored by section rather than by printed page (see
// core/liguori_sections.ts): each work read from the runs of scans that hold
// it, in whichever copy, one copy for each part. The ten volumes are tomes of
// four editions:
//   01  Paris, Gauthier, 1838, tomes I-II bound together: Books I-III to n. 706
//   02  Paris, Le Clère, tome II: Book III, nn. 121-931
//   03  "Editio caeteris correctior", 1822, tome III: Book III's contracts to
//       its end, and Book IV to n. 159
//   04  Gauthier, 1835, tome IV: Book IV from n. 140, Book V, Book VI to n. 538
//   05  1822, tome V: Book VI, nn. 189-552 (all in 04)
//   06  1822, tome VI: Book VI, nn. 539-977
//   07  1822, tome VII: Book VI, nn. 978-1148 (Matrimony), Book VII
//   08  Gauthier, 1838, tome VIII: the Praxis Confessarii, the Examen
//       Ordinandorum, Mansi's Epitome of Benedict XIV, De Romanorum
//       Pontificum decretis, and Appendices II (De Privilegiis) and III
//       (Dissertatio de justa prohibitione librorum)
//   09, 10  Mechelen, 1852, tomes IX-X: the same as 08
// Gauthier's are preferred where there's more than one copy. Book II, tract 2
// (De Spe, nn. 20-21) is in no copy: surya read the page it begins on as a
// list, and lost most of it. The Epitome (Mansi's) and De Romanorum
// Pontificum decretis (the editors') aren't Liguori's, and are left out.
// Pure data.
import type { Numbering } from './liguori_sections.ts';

export const LIGUORI = "Liguori, Alfonso Maria de', Saint, 1696-1787";

export const LIGUORI_DIR = '../latin_pdfs/230_De_Ligorio_Alphonsus';

// A volume's surya results folder, in LIGUORI_DIR's results/surya
export const liguoriVolume = (volume: number): string => (
  `1696-1787,_De_Ligorio_Alphonsus,_Theologia_Moralis_Vol_${ String(volume).padStart(2, '0') },_LT`
);

// Scans of a volume (firstScan to lastScan, numbered from 1) holding a part
// of a work: where it begins (its book, treatise, chapter, when the scans
// begin without their headings, or its dubium; its first paragraph's number, and its last
// when another copy goes on from the next), and how the edition numbers its
// paragraphs
export type LiguoriRun = {
  volume: number,
  firstScan: number,
  lastScan: number,
  from: {
    book: number, treatise?: number, chapter?: number, dubium?: number, number?: number, last?: number,
    numbering: Numbering,
  },
};

// A work: its book's id and title, its runs in order, and whether it's in
// books (the Theologia Moralis, cited "lib. 6, n. 432") or not (the Praxis
// Confessarii, "n. 12")
export type LiguoriWork = { id: string, title: string, byBook: boolean, runs: LiguoriRun[] };

export const LIGUORI_WORKS: LiguoriWork[] = [
  {
    id:     'liguori-theologia-moralis',
    title:  'Theologia Moralis',
    byBook: true,
    runs:   [
      // Books I and II, Book III tract 1
      { volume: 1, firstScan: 15, lastScan: 332, from: { book: 1, number: 1, numbering: 'paragraph' } },
      // Book III, tracts 2 to 5 (to n. 706); the index of tome II after
      { volume: 1, firstScan: 347, lastScan: 767, from: { book: 3, number: 121, numbering: 'paragraph' } },
      // Book III, tract 5, chapter 3 (contracts), to chapter 4, dubium 2
      {
        volume: 2, firstScan: 517, lastScan: 710,
        from:   { book: 3, treatise: 5, chapter: 3, number: 707, numbering: 'paragraph' },
      },
      // Book III, tract 5, chapter 4, from dubium 3; tract 6
      {
        volume: 3, firstScan: 221, lastScan: 346,
        from:   { book: 3, treatise: 5, chapter: 4, number: 932, numbering: 'margin' },
      },
      // Book IV to n. 139 (its religious and clerics)
      { volume: 3, firstScan: 347, lastScan: 506, from: { book: 4, number: 1, last: 139, numbering: 'margin' } },
      // Book IV from n. 140 (the Hours), Book V, Book VI to n. 188
      // (Baptism and Confirmation); the index of their part of the tome after
      {
        volume: 4, firstScan: 13, lastScan: 446,
        from:   { book: 4, chapter: 2, dubium: 2, number: 140, numbering: 'paragraph' },
      },
      // Book VI, tract 3 (the Eucharist), tract 4 to n. 538 (Penance)
      {
        volume: 4, firstScan: 463, lastScan: 832,
        from:   { book: 6, treatise: 3, number: 189, numbering: 'paragraph' },
      },
      // Book VI from n. 539 (Penance, chapter 2) to Matrimony
      {
        volume: 6, firstScan: 1, lastScan: 551,
        from:   { book: 6, treatise: 4, chapter: 2, number: 539, numbering: 'margin' },
      },
      // Book VI, Matrimony from chapter 3 (n. 978); Book VII
      {
        volume: 7, firstScan: 1, lastScan: 506,
        from:   { book: 6, treatise: 6, chapter: 3, number: 978, numbering: 'margin' },
      },
    ],
  },
  {
    id:     'liguori-praxis-confessarii',
    title:  'Praxis Confessarii ad bene excipiendas confessiones',
    byBook: false,
    runs:   [{ volume: 8, firstScan: 21, lastScan: 165, from: { book: 1, number: 1, numbering: 'plain' } }],
  },
  {
    id:     'liguori-examen-ordinandorum',
    title:  'Examen Ordinandorum',
    byBook: false,
    runs:   [{ volume: 8, firstScan: 169, lastScan: 231, from: { book: 1, number: 1, numbering: 'paragraph' } }],
  },
  {
    id:     'liguori-de-privilegiis',
    title:  'De Privilegiis',
    byBook: false,
    runs:   [{ volume: 8, firstScan: 496, lastScan: 565, from: { book: 1, number: 1, numbering: 'paragraph' } }],
  },
  {
    id:     'liguori-dissertatio-de-prohibitione-librorum',
    title:  'Dissertatio de justa prohibitione et abolitione librorum nocuae lectionis',
    byBook: false,
    runs:   [{ volume: 8, firstScan: 566, lastScan: 612, from: { book: 1, numbering: 'paragraph' } }],
  },
];
