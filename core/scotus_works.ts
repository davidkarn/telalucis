// John Duns Scotus's works in the Vivès edition (Joannis Duns Scoti Opera
// Omnia, Paris, Vivès, 1891-1895, 26 volumes, Wadding's of 1639 with its
// commentaries), OCR'd with surya a volume at a time (../latin_pdfs, from
// archive.org's operaomni01duns...operaomnia26duns; corrected with
// correct-ocr, the summaries in their margins dropped: see
// withoutMarginBlocks in core/margin_notes.ts), imported each a book of its
// own as St. Bonaventure's are (see core/quaracchi_works.ts and
// cli/commands/import_quaracchi.command.ts, --edition scotus), their pages
// numbered as the edition numbers them, so that citations of it by volume and
// page ("Vivès XX, 164") find them.
//
// The Opus Oxoniense (the Ordinatio, vols. VIII-XXI, with Lychetus's
// commentary, and Hiquaeus's on the fourth book) and the Reportata
// Parisiensia (XXII-XXIV) a volume a book, cited by book, distinction and
// question (see core/scotus_sentences.ts); the Quaestiones on the
// Metaphysics (VII) by book and question, the Quodlibeta (XXV-XXVI) by
// question (see core/quaracchi_divisions.ts); the rest (I-VI, the logic,
// physics and the shorter works; the end of XXVI) a volume a book, by page.
// Each runs from its page 1 (or its first page) to its last page before the
// volume's index. Three volumes lack a gathering of 16 pages in the scans
// (III, VI, XI): their pages are in two runs. Pure data.
import type { DivisionType } from './quaracchi_divisions.ts';
import type { QuaracchiWork } from './quaracchi_works.ts';
import { toRoman } from './quaracchi_works.ts';

export const SCOTUS = 'Duns Scotus, John, approximately 1266-1308';

export const SCOTUS_DIR = '../latin_pdfs';

// A volume's surya results folder (and its archive.org identifier)
export const scotusVolume = (volume: number): string => (
  volume <= 15 ? `operaomni${ String(volume).padStart(2, '0') }duns` : `operaomnia${ volume }duns`
);

// Runs of a volume's scans: [first scan, last scan] (the offset of its
// pages read from their heads)
type Runs = [number, number][];

const scansOf = (volume: number, runs: Runs): QuaracchiWork['scans'] => (
  runs.map(([firstScan, lastScan]) => ({
    results: scotusVolume(volume), archive: scotusVolume(volume), firstScan, lastScan,
  }))
);

const work = (w: {
  id: string, title: string, volume: number, runs: Runs, pages: [number, number], places: QuaracchiWork['places'],
}): QuaracchiWork => ({
  id:        `scotus-${ w.id }`,
  title:     w.title,
  author:    SCOTUS,
  volume:    w.volume,
  scans:     scansOf(w.volume, w.runs),
  numbering: 'arabic',
  pages:     w.pages,
  places:    w.places,
});

// The volumes cited by page only, a book each: [volume, its contents, runs,
// first and last page]
const BY_PAGE: [number, string, Runs, [number, number]][] = [
  [1, 'Grammatica speculativa; Quaestiones in Porphyrium, Praedicamenta et Perihermenias', [[15, 616]], [1, 602]],
  [2, 'Quaestiones in libros Elenchorum, Priorum et Posteriorum; In libros Physicorum I-III', [[9, 686]], [1, 678]],
  [3, 'In libros Physicorum IV-VIII; Quaestiones super libros De anima', [[9, 248], [249, 770]], [1, 778]],
  [4, 'Meteorologicorum libri; De rerum principio; Tractatus de primo principio', [[11, 810]], [1, 800]],
  [5, 'Theoremata; De cognitione Dei; Miscellanea; Expositio in Metaphysicam', [[9, 734]], [1, 726]],
  [6, 'Expositio in XII libros Metaphysicorum; Conclusiones metaphysicae', [[13, 445], [446, 664]], [1, 668]],
];

const ORDINAL = ['Primum', 'Secundum', 'Tertium', 'Quartum'];

// The Opus Oxoniense's volumes: [volume, book, first and last distinction,
// runs, first and last page]
const OXONIENSE: [number, number, [number, number], Runs, [number, number]][] = [
  [8, 1, [1, 2], [[9, 654]], [1, 646]],
  [9, 1, [3, 13], [[9, 921]], [1, 913]],
  [10, 1, [14, 48], [[9, 790]], [1, 782]],
  [11, 2, [1, 2], [[7, 70], [71, 560]], [1, 570]],
  [12, 2, [3, 14], [[11, 690]], [1, 680]],
  [13, 2, [15, 44], [[9, 508]], [1, 500]],
  [14, 3, [1, 22], [[9, 788]], [1, 780]],
  [15, 3, [23, 40], [[9, 1108]], [1, 1100]],
  [16, 4, [1, 7], [[9, 718]], [1, 710]],
  [17, 4, [8, 13], [[9, 784]], [1, 776]],
  [18, 4, [14, 22], [[9, 836]], [1, 828]],
  [19, 4, [23, 42], [[9, 574]], [1, 566]],
  [20, 4, [43, 48], [[9, 550]], [1, 542]],
  [21, 4, [49, 50], [[9, 584]], [1, 576]],
];

// The Reportata's volumes: [volume, the book it begins in, the last it has,
// its first distinction and last, its contents, runs, first and last page]
const REPORTATA: [number, number, number, [number, number], string, Runs, [number, number]][] = [
  [22, 1, 2, [1, 11], 'Lib. I; Lib. II, Dist. 1-11', [[7, 684]], [1, 678]],
  [23, 2, 4, [12, 6], 'Lib. II, Dist. 12-44; Lib. III; Lib. IV, Dist. 1-6', [[7, 664]], [1, 658]],
  [24, 4, 4, [7, 50], 'Lib. IV, Dist. 7-49', [[9, 696]], [1, 688]],
];

const QUODLIBET_LEVELS: DivisionType[] = ['question'];

export const SCOTUS_WORKS: QuaracchiWork[] = [
  ...BY_PAGE.map(([volume, contents, runs, pages]) => work({
    id:     `opera-omnia-${ volume }`,
    title:  `Opera Omnia, Tomus ${ toRoman(volume) }: ${ contents }`,
    volume, runs, pages,
    places: { kind: 'pages' },
  })),
  work({
    id:     'quaestiones-in-metaphysicam',
    title:  'Quaestiones subtilissimae super libros Metaphysicorum Aristotelis',
    volume: 7,
    runs:   [[3, 708]],
    pages:  [1, 706],
    places: { kind: 'divisions', levels: ['book', 'question'] },
  }),
  ...OXONIENSE.map(([volume, book, [from, to], runs, pages]) => work({
    id:     `opus-oxoniense-${ toRoman(book).toLowerCase() }-${ from }-${ to }`,
    title:  `Opus Oxoniense (Quaestiones in ${ ORDINAL[book - 1] } Librum Sententiarum), Dist. ${ from }-${ to }`,
    volume, runs, pages,
    places: { kind: 'scotus-sentences', book, lastBook: book, distinctions: [from, to] },
  })),
  ...REPORTATA.map(([volume, book, lastBook, distinctions, contents, runs, pages]) => work({
    id:     `reportata-parisiensia-${ toRoman(volume).toLowerCase() }`,
    title:  `Reportata Parisiensia, ${ contents }`,
    volume, runs, pages,
    places: { kind: 'scotus-sentences', book, lastBook, distinctions },
  })),
  work({
    id:     'quodlibeta-1-13',
    title:  'Quaestiones Quodlibetales, Quaestiones I-XIII',
    volume: 25,
    runs:   [[9, 594]],
    pages:  [1, 586],
    places: { kind: 'divisions', levels: QUODLIBET_LEVELS },
  }),
  work({
    id:     'quodlibeta-14-21',
    title:  'Quaestiones Quodlibetales, Quaestiones XIV-XXI',
    volume: 26,
    runs:   [[9, 353]],
    pages:  [1, 345],
    // (its first question numbered as read: "QUÆSTIO XIV.")
    places: { kind: 'divisions', levels: QUODLIBET_LEVELS, options: { asRead: true } },
  }),
  work({
    id:     'opera-omnia-26-appendix',
    title:  'Opera Omnia, Tomus XXVI: Conciliationes locorum quodlibetalium; De perfectione statuum',
    volume: 26,
    runs:   [[354, 576]],
    pages:  [346, 568],
    places: { kind: 'pages' },
  }),
];
