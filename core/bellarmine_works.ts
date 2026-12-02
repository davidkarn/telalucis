// St. Robert Bellarmine's works in the Naples edition (Roberti Cardinalis
// Bellarmini Opera Omnia, Naples, Giuliano, 1856-1862, 6 volumes; the fifth
// not among them), OCR'd with surya a volume at a time
// (../latin_pdfs/229_Bellarminus,_Robertus; corrected with correct-ocr) and
// imported each a book of its own as St. Albert's are (see
// core/albert_works.ts and cli/commands/import_quaracchi.command.ts,
// --edition bellarmine), their pages numbered as the edition numbers them.
//
// The Controversies (vols. I-IV), a book each of its "controversiae
// generales" (De verbo Dei, De Christo, ...), cited by book and chapter
// ("De Rom. Pont. lib. 2, c. 3"), each from its preface or first book to its
// last page of text, without its title page and index of chapters before it
// (its contents are read from its places) nor the volume's indexes after;
// the sacraments of the fifth controversy of vol. III, a book each, and the
// first of vol. IV, each a single book ("LIBER UNICUS"), by chapter; and his
// spiritual works (vol. VI), the shorter ones by book and chapter, De
// scriptoribus ecclesiasticis, the catechism and De ascensione mentis (by
// its "gradus") by page. The volumes aren't on archive.org: the books have
// no link to their scans. Pure data.
import type { DivisionType } from './quaracchi_divisions.ts';
import type { QuaracchiWork } from './quaracchi_works.ts';

export const BELLARMINE = 'Bellarmino, Roberto Francesco Romolo, Saint, 1542-1621';

export const BELLARMINE_DIR = '../latin_pdfs/229_Bellarminus,_Robertus';

// the years of the volumes there are
const YEARS: Record<number, number> = { 1: 1856, 2: 1857, 3: 1858, 4: 1858, 6: 1862 };

// A volume's surya results folder (and PDF name), in BELLARMINE_DIR's results
export const bellarmineVolume = (volume: number): string => (
  `1542-1621,_Bellarminus_Robertus,_Opera_Omnia_(Vol_${ String(volume).padStart(2, '0') }_${ YEARS[volume] }),_LT`
);

const BOOKS: DivisionType[]    = ['book', 'chapter'];
const CHAPTERS: DivisionType[] = ['chapter'];

// [its id (after "bellarmine-"), title, volume, its scans (in runs, numbered
// on from one to the next but for pages missing between; with what's added
// to a scan's number for its page's, where they're out of order), its first
// and last pages, how it's divided (by page only: null), its language if
// not Latin]
type BellarmineWork = [
  string, string, number, ([number, number] | [number, number, number])[], [number, number],
  DivisionType[] | null, string?,
];

const bellarmineWork = ([id, title, volume, scans, pages, levels, language]: BellarmineWork): QuaracchiWork => ({
  id:        `bellarmine-${ id }`,
  title,
  author:    BELLARMINE,
  volume,
  scans:     scans.map(([firstScan, lastScan, offset]) => ({
    results: bellarmineVolume(volume),
    firstScan,
    lastScan,
    ...(offset === undefined ? {} : { offset }),
  })),
  numbering: 'arabic',
  pages,
  places:    levels === null ? { kind: 'pages' } : { kind: 'divisions', levels },
  ...(language === undefined ? {} : { language }),
});

export const BELLARMINE_WORKS: QuaracchiWork[] = ([
  // vol. I: its preface to all the Controversies first
  ['de-verbo-dei', 'Disputationes de Controversiis: De Verbo Dei', 1, [[20, 144]], [17, 141], BOOKS],
  // its pages 265-268 bound in reverse
  [
    'de-christo', 'Disputationes de Controversiis: De Christo', 1,
    [[150, 267], [271, 271, -6], [270, 270, -4], [269, 269, -2], [268, 268, 0], [272, 301]], [147, 298], BOOKS,
  ],
  // its pages 309-312 bound after 313-316
  [
    'de-summo-pontifice', 'Disputationes de Controversiis: De Summo Pontifice', 1,
    [[308, 311], [316, 319, -7], [312, 315, 1], [320, 543]], [305, 540], BOOKS,
  ],
  // vol. II
  [
    'de-conciliis-et-ecclesia', 'Disputationes de Controversiis: De Conciliis et Ecclesia', 2, [[12, 145]],
    [7, 140], BOOKS,
  ],
  [
    'de-membris-ecclesiae', 'Disputationes de Controversiis: De Membris Ecclesiae (De Clericis, Monachis, Laicis)',
    2, [[150, 351]], [145, 346], BOOKS,
  ],
  ['de-purgatorio', 'Disputationes de Controversiis: De Purgatorio', 2, [[356, 415]], [351, 410], BOOKS],
  [
    'de-ecclesia-triumphante', 'Disputationes de Controversiis: De Ecclesia Triumphante', 2, [[420, 563]],
    [415, 558], BOOKS,
  ],
  // vol. III
  [
    'de-sacramentis-in-genere', 'Disputationes de Controversiis: De Sacramentis in Genere', 3, [[16, 147]],
    [17, 148], BOOKS,
  ],
  [
    'de-baptismo-et-confirmatione', 'Disputationes de Controversiis: De Baptismo et Confirmatione', 3,
    [[152, 233]], [153, 234], BOOKS,
  ],
  [
    'de-eucharistia', 'Disputationes de Controversiis: De Sacramento Eucharistiae (et de Missa)', 3, [[242, 575]],
    [243, 576], BOOKS,
  ],
  ['de-poenitentia', 'Disputationes de Controversiis: De Poenitentia', 3, [[580, 745]], [581, 746], BOOKS],
  [
    'de-extrema-unctione', 'Disputationes de Controversiis: De Extrema Unctione', 3, [[750, 761]], [751, 762],
    CHAPTERS,
  ],
  ['de-ordine', 'Disputationes de Controversiis: De Sacramento Ordinis', 3, [[762, 773]], [763, 774], CHAPTERS],
  [
    'de-matrimonio', 'Disputationes de Controversiis: De Sacramento Matrimonii', 3, [[774, 859]], [775, 860],
    CHAPTERS,
  ],
  // vol. IV
  [
    'de-gratia-primi-hominis', 'Disputationes de Controversiis: De Gratia Primi Hominis', 4, [[16, 45]], [17, 46],
    CHAPTERS,
  ],
  [
    'de-amissione-gratiae', 'Disputationes de Controversiis: De Amissione Gratiae et Statu Peccati', 4, [[51, 255]],
    [52, 256], BOOKS,
  ],
  [
    'de-gratia-et-libero-arbitrio', 'Disputationes de Controversiis: De Gratia et Libero Arbitrio', 4, [[266, 458]],
    [267, 459], BOOKS,
  ],
  ['de-justificatione', 'Disputationes de Controversiis: De Justificatione', 4, [[459, 634]], [460, 635], BOOKS],
  [
    'de-bonis-operibus', 'Disputationes de Controversiis: De Bonis Operibus in Particulari', 4, [[635, 727]],
    [636, 728], BOOKS,
  ],
  // vol. VI: its pages 362-363 and 501-504 (before De officio principis's
  // first book) aren't among the scans
  ['de-scriptoribus-ecclesiasticis', 'De Scriptoribus Ecclesiasticis', 6, [[3, 142]], [3, 142], null],
  ['dottrina-cristiana', 'Dottrina Cristiana', 6, [[143, 204]], [143, 204], null, 'it'],
  ['de-ascensione-mentis', 'De Ascensione Mentis in Deum', 6, [[205, 266]], [205, 266], null],
  ['de-aeterna-felicitate', 'De Aeterna Felicitate Sanctorum', 6, [[267, 326]], [267, 326], BOOKS],
  ['de-gemitu-columbae', 'De Gemitu Columbae', 6, [[327, 361], [362, 394]], [327, 396], BOOKS],
  ['de-septem-verbis', 'De Septem Verbis a Christo in Cruce Prolatis', 6, [[395, 442]], [397, 444], BOOKS],
  ['de-arte-bene-moriendi', 'De Arte Bene Moriendi', 6, [[443, 498]], [445, 500], BOOKS],
  ['de-officio-principis', 'De Officio Principis Christiani', 6, [[501, 614]], [505, 618], BOOKS],
] as BellarmineWork[]).map(bellarmineWork);
