// St. Albert the Great's works in Borgnet's edition (B. Alberti Magni Opera
// Omnia, Paris, Vivès, 1890-1899, 38 volumes), OCR'd with surya a volume at
// a time (../latin_pdfs/225_Albertus_Magnus; corrected with correct-ocr, and
// the notes in their margins read again with ../ocr_margin_notes.py),
// imported each a book of its own as St. Bonaventure's are (see
// core/quaracchi_works.ts and cli/commands/import_quaracchi.command.ts,
// --edition borgnet), their pages numbered as the edition numbers them, so
// that citations of it by volume and page ("ed. Borgnet XXV, 30") find them.
//
// So far his commentaries on Aristotle and his other works of natural
// philosophy (vols. I-XII), each a book (see ALBERT_PHILOSOPHY); the
// Commentary on the Sentences (vols. XXV-XXX), a volume a book:
// the first and fourth books are two volumes each, each numbered from page
// 1; and the Summa theologiae (XXXI-XXXIII: its second part in two volumes,
// its questions numbered on from one to the other) and the Summa de
// creaturis (XXXIV-XXXV), each part's questions numbered through it, cited
// by part, question, member, article and particula ("S. th. II, q. 4, m. 2,
// a. 5"), their treatises left out (see core/quaracchi_divisions.ts). Each
// runs from its prologue (or first distinction) to its last page of text,
// without the indexes after (its contents are read from its places). The
// volumes on archive.org are another copy, scanned with a few more pages
// before the text (archiveOffset). Pure data.
import type { DivisionType } from './quaracchi_divisions.ts';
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

export const ALBERT_SENTENCES: QuaracchiWork[] = [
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

// A volume of a Summa: its id (after "albert-"), title, part, the divisions
// it's cited by, its scans in runs (with the number added to a scan's for
// its page, where the run's own heads can't say), its first and last pages,
// and how many more scans the copy on archive.org has before one of them
const summaVolume = (v: {
  id: string, title: string, volume: number, part: number, levels: DivisionType[],
  scans: [number, number, number?][], pages: [number, number], archiveOffset: number,
}): QuaracchiWork => ({
  id:        `albert-${ v.id }`,
  title:     v.title,
  author:    ALBERT,
  volume:    v.volume,
  scans:     v.scans.map(([firstScan, lastScan, offset]) => ({
    results:       borgnetVolume(v.volume),
    archive:       `operaomniaexedit${ v.volume }albe`,
    firstScan,
    lastScan,
    archiveOffset: v.archiveOffset,
    ...(offset === undefined ? {} : { offset }),
  })),
  numbering: 'arabic',
  pages:     v.pages,
  places:    {
    kind:    'divisions',
    levels:  v.levels,
    prefix:  [{ type: 'part', value: v.part }],
    // the second volume of a part begins where the first ends
    options: { asRead: true, sparse: true },
  },
});

const THEOLOGIAE: DivisionType[] = ['question', 'member', 'article', 'particula'];
const CREATURIS: DivisionType[]  = ['question', 'article', 'particula'];

export const ALBERT_SUMMAE: QuaracchiWork[] = [
  summaVolume({
    id: 'summa-theologiae-i', title: 'Summa Theologiae, Pars I', volume: 31, part: 1, levels: THEOLOGIAE,
    scans: [[3, 902]], pages: [1, 900], archiveOffset: 6,
  }),
  summaVolume({
    id: 'summa-theologiae-ii-1-67', title: 'Summa Theologiae, Pars II (Quaest. I-LXVII)', volume: 32, part: 2,
    levels: THEOLOGIAE, scans: [[6, 631]], pages: [1, 626], archiveOffset: 3,
  }),
  summaVolume({
    id: 'summa-theologiae-ii-68-141', title: 'Summa Theologiae, Pars II (Quaest. LXVIII-CXLI)', volume: 33,
    part: 2, levels: THEOLOGIAE, scans: [[6, 489]], pages: [1, 484], archiveOffset: 3,
  }),
  // numbered on from the Compendium theologicae veritatis before it (pages
  // 1-306, not among the scans); its scans 43-44, 53-54, 56-57, 115-116,
  // 286-287 and 378-379 are those before them again, and its pages 321-322
  // aren't among them
  summaVolume({
    id: 'summa-de-creaturis-i', title: 'Summa de Creaturis, Pars I: De Quatuor Coaequaevis', volume: 34, part: 1,
    levels: CREATURIS,
    scans: [
      [5, 20, 302], [21, 42, 304], [45, 52, 302], [55, 55, 300], [58, 114, 298], [117, 285, 296], [288, 377, 294],
      [380, 470, 292],
    ],
    pages: [307, 762], archiveOffset: 304,
  }),
  summaVolume({
    id: 'summa-de-creaturis-ii', title: 'Summa de Creaturis, Pars II: De Homine', volume: 35, part: 2,
    levels: CREATURIS, scans: [[6, 667]], pages: [1, 662], archiveOffset: 5,
  }),
];

// A volume's item on archive.org
const archiveItem = (volume: number): string => `operaomniaexedit${ String(volume).padStart(2, '0') }albe`;

// A work of the commentaries on Aristotle and the other works of natural
// philosophy (vols. I-XII): its id (after "albert-"), title, volume, scans
// in runs (as summaVolume's), first and last pages, the divisions it's cited
// by (by book, treatise and chapter, "II de Anima, tr. 4, c. 12"; a work of
// one book by treatise and chapter; null: by page only), and how many more
// scans the copy on archive.org has before its first
type BorgnetWork = [
  string, string, number, [number, number, number?][], [number, number], DivisionType[] | null, number,
];

const BOOKS: DivisionType[]    = ['book', 'treatise', 'chapter'];
const TREATISES: DivisionType[] = ['treatise', 'chapter'];

const borgnetWork = ([id, title, volume, scans, pages, levels, archiveOffset]: BorgnetWork): QuaracchiWork => ({
  id:        `albert-${ id }`,
  title,
  author:    ALBERT,
  volume,
  scans:     scans.map(([firstScan, lastScan, offset]) => ({
    results: borgnetVolume(volume),
    archive: archiveItem(volume),
    firstScan,
    lastScan,
    archiveOffset,
    ...(offset === undefined ? {} : { offset }),
  })),
  numbering: 'arabic',
  pages,
  // (the second volume of De animalibus begins at its thirteenth book, of a
  // Gospel's commentary at a chapter after the first)
  places:    levels === null ? { kind: 'pages' } : { kind: 'divisions', levels, options: { asRead: true } },
});

export const ALBERT_PHILOSOPHY: QuaracchiWork[] = ([
  ['de-praedicabilibus', 'Liber de Praedicabilibus', 1, [[78, 225]], [1, 148], TREATISES, 5],
  ['de-praedicamentis', 'Liber de Praedicamentis', 1, [[226, 381]], [149, 304], TREATISES, 5],
  ['de-sex-principiis', 'Liber de Sex Principiis', 1, [[382, 449]], [305, 372], TREATISES, 5],
  ['perihermenias', 'Libri II Perihermenias', 1, [[450, 535]], [373, 458], BOOKS, 5],
  ['priora-analytica', 'Libri II Priorum Analyticorum', 1, [[536, 887]], [459, 810], BOOKS, 5],
  ['posteriora-analytica', 'Libri II Posteriorum Analyticorum', 2, [[6, 237]], [1, 232], BOOKS, 3],
  ['topica', 'Libri VIII Topicorum', 2, [[238, 529]], [233, 524], BOOKS, 5],
  ['elenchi', 'Libri II Elenchorum', 2, [[530, 719]], [525, 714], BOOKS, 19],
  // its scans 389-390 are those before them again
  ['physica', 'Libri VIII Physicorum', 3, [[4, 388], [391, 639]], [1, 634], BOOKS, 7],
  ['de-caelo-et-mundo', 'Libri IV de Caelo et Mundo', 4, [[5, 326]], [1, 322], BOOKS, 4],
  ['de-generatione-et-corruptione', 'Libri II de Generatione et Corruptione', 4, [[349, 462]], [345, 458], BOOKS, 8],
  ['meteora', 'Libri IV Meteororum', 4, [[481, 812]], [477, 808], BOOKS, 10],
  ['mineralia', 'Libri V Mineralium', 5, [[6, 109]], [1, 104], BOOKS, 3],
  // its scans 213-214 and 303-304 are those before them again
  ['de-anima', 'Libri III de Anima', 5, [[122, 212], [215, 302], [305, 429]], [117, 420], BOOKS, 3],
  // its scans 133 and 438-439 likewise
  ['metaphysica', 'Libri XIII Metaphysicorum', 6, [[4, 132], [134, 437], [440, 758]], [1, 752], BOOKS, 5],
  // its pages 149, 271, 479-480 and 515 aren't among the scans
  [
    'ethica', 'Libri X Ethicorum', 7, [[4, 151], [152, 272], [273, 479], [480, 513], [514, 639]], [1, 641], BOOKS, 7,
  ],
  ['politica', 'Libri VIII Politicorum', 8, [[6, 809]], [1, 804], ['book', 'chapter'], 3],
  ['de-sensu-et-sensato', 'Liber de Sensu et Sensato', 9, [[6, 99]], [1, 94], TREATISES, 5],
  ['de-memoria-et-reminiscentia', 'Liber de Memoria et Reminiscentia', 9, [[102, 123]], [97, 118], TREATISES, 5],
  ['de-somno-et-vigilia', 'Libri III de Somno et Vigilia', 9, [[126, 213]], [121, 208], BOOKS, 5],
  ['de-spiritu-et-respiratione', 'Libri II de Spiritu et Respiratione', 9, [[218, 257]], [213, 252], BOOKS, 5],
  ['de-motibus-animalium', 'Libri II de Motibus Animalium', 9, [[262, 305]], [257, 300], BOOKS, 5],
  [
    'de-aetate', 'Liber de Aetate, sive de Juventute et Senectute', 9, [[310, 325]], [305, 320], TREATISES, 5,
  ],
  ['de-nutrimento-et-nutribili', 'Liber de Nutrimento et Nutribili', 9, [[328, 347]], [323, 342], TREATISES, 5],
  ['de-morte-et-vita', 'Liber de Morte et Vita', 9, [[350, 377]], [345, 372], TREATISES, 5],
  [
    'de-natura-et-origine-animae', 'Liber de Natura et Origine Animae', 9, [[380, 439]], [375, 434], TREATISES, 5,
  ],
  [
    'de-unitate-intellectus', 'Libellus de Unitate Intellectus contra Averroem', 9, [[442, 479]], [437, 474],
    ['chapter'], 5,
  ],
  ['de-intellectu-et-intelligibili', 'Libri II de Intellectu et Intelligibili', 9, [[482, 527]], [477, 522], BOOKS, 5],
  ['de-natura-locorum', 'Liber de Natura Locorum', 9, [[532, 587]], [527, 582], TREATISES, 5],
  [
    'de-causis-proprietatum-elementorum', 'Libri II de Causis et Proprietatibus Elementorum', 9, [[590, 659]],
    [585, 654], BOOKS, 7,
  ],
  // in numbered paragraphs
  ['de-passionibus-aeris', 'Liber de Passionibus Aeris', 9, [[664, 687]], [659, 682], null, 7],
  // its pages 33-48 aren't among the scans
  ['de-vegetabilibus', 'Libri VII de Vegetabilibus et Plantis', 10, [[6, 37], [38, 295]], [1, 306], BOOKS, 5],
  ['de-motibus-progressivis', 'Liber de Motibus Progressivis', 10, [[310, 347]], [321, 358], TREATISES, 21],
  [
    'de-causis-et-processu-universitatis', 'Libri II de Causis et Processu Universitatis', 10, [[350, 609]],
    [361, 620], BOOKS, 21,
  ],
  ['speculum-astronomiae', 'Speculum Astronomiae', 10, [[618, 639]], [629, 650], ['chapter'], 23],
  // its scans 190-191, 214-215 and 532-533 are those before them again
  [
    'de-animalibus-i-xii', 'De Animalibus, Libri I-XII', 11, [[5, 189], [192, 213], [216, 531], [534, 668]],
    [1, 658], BOOKS, 10,
  ],
  ['de-animalibus-xiii-xxvi', 'De Animalibus, Libri XIII-XXVI', 12, [[4, 585]], [1, 582], BOOKS, 7],
] as BorgnetWork[]).map(borgnetWork);

const CHAPTERS: DivisionType[] = ['chapter'];

// His commentaries on Scripture (vols. XVIII-XXIV), each book's a work (a
// Gospel's in two volumes, two), and on Dionysius (vol. XIV), cited by
// chapter ("In Matth. c. 5", "In De cael. hier. c. 7"), as borgnetWork's
export const ALBERT_COMMENTARIES: QuaracchiWork[] = ([
  // its scans 439-440, 867-868 and 903-904 are those before them again
  [
    'in-de-caelesti-hierarchia', 'Commentarii in De Caelesti Hierarchia', 14, [[6, 438], [441, 459]], [1, 452],
    CHAPTERS, 12,
  ],
  ['in-de-ecclesiastica-hierarchia', 'Commentarii in De Ecclesiastica Hierarchia', 14, [[476, 813]], [469, 806], CHAPTERS, 3],
  ['in-de-mystica-theologia', 'Commentarii in De Mystica Theologia', 14, [[818, 866], [869, 871]], [811, 862], CHAPTERS, 3],
  ['in-epistolas-dionysii', 'Commentarii in Epistolas B. Dionysii', 14, [[876, 902], [905, 1039]], [867, 1028], null, 1],
  ['de-muliere-forti', 'Liber de Muliere Forti', 18, [[6, 201]], [1, 196], CHAPTERS, 3],
  ['in-threnos', 'Commentarii in Threnos Jeremiae', 18, [[248, 343]], [243, 338], CHAPTERS, 5],
  ['in-baruch', 'Commentarii in Baruch', 18, [[360, 449]], [355, 444], CHAPTERS, 5],
  ['in-danielem', 'Commentarii in Danielem', 18, [[452, 647]], [447, 642], CHAPTERS, 5],
  // (with the prologue to the twelve prophets)
  ['in-osee', 'Commentarii in Osee', 19, [[6, 129]], [1, 124], CHAPTERS, 3],
  ['in-joel', 'Commentarii in Joel', 19, [[132, 183]], [127, 178], CHAPTERS, 5],
  ['in-amos', 'Commentarii in Amos', 19, [[186, 273]], [181, 268], CHAPTERS, 5],
  ['in-abdiam', 'Commentarii in Abdiam', 19, [[276, 289]], [271, 284], CHAPTERS, 7],
  ['in-jonam', 'Commentarii in Jonam', 19, [[292, 317]], [287, 312], CHAPTERS, 7],
  ['in-michaeam', 'Commentarii in Michaeam', 19, [[320, 379]], [315, 374], CHAPTERS, 9],
  ['in-nahum', 'Commentarii in Nahum', 19, [[382, 415]], [377, 410], CHAPTERS, 15],
  // its scan 450 is the one before it again
  ['in-habacuc', 'Commentarii in Habacuc', 19, [[418, 449], [451, 460]], [413, 454], CHAPTERS, 15],
  ['in-sophoniam', 'Commentarii in Sophoniam', 19, [[463, 494]], [457, 488], CHAPTERS, 14],
  ['in-aggaeum', 'Commentarii in Aggaeum', 19, [[497, 520]], [491, 514], CHAPTERS, 16],
  ['in-zachariam', 'Commentarii in Zachariam', 19, [[523, 618]], [517, 612], CHAPTERS, 16],
  ['in-malachiam', 'Commentarii in Malachiam', 19, [[621, 656]], [615, 650], CHAPTERS, 18],
  ['in-matthaeum-i-xx', 'Enarrationes in Matthaeum (Cap. I-XX)', 20, [[6, 717]], [1, 712], CHAPTERS, 5],
  ['in-matthaeum-xxi-xxviii', 'Enarrationes in Matthaeum (Cap. XXI-XXVIII)', 21, [[6, 241]], [1, 236], CHAPTERS, 3],
  ['in-marcum', 'Enarrationes in Marcum', 21, [[344, 767]], [339, 762], CHAPTERS, 3],
  // its pages 69-70 and 88 aren't among the scans
  ['in-lucam-i-ix', 'Enarrationes in Lucam (Cap. I-IX)', 22, [[7, 74], [75, 91], [92, 703]], [1, 700], CHAPTERS, 2],
  // its pages 344-345 aren't among the scans; its scans 453-454, 539-540,
  // 679-680 and 711-714 are those before them again
  [
    'in-lucam-x-xxiv', 'Enarrationes in Lucam (Cap. X-XXIV)', 23,
    [[6, 348], [349, 452], [455, 538], [541, 678], [681, 710], [715, 791]], [1, 778], CHAPTERS, 3,
  ],
  // its pages 186-187 aren't among the scans; its scans 711-712 are those
  // before them again
  ['in-joannem', 'Enarrationes in Joannem', 24, [[6, 190], [191, 710], [713, 725]], [1, 720], CHAPTERS, 7],
] as BorgnetWork[]).map(borgnetWork);

export const ALBERT_WORKS: QuaracchiWork[] = [
  ...ALBERT_PHILOSOPHY, ...ALBERT_COMMENTARIES, ...ALBERT_SENTENCES, ...ALBERT_SUMMAE,
];
