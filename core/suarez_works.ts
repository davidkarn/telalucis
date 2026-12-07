// Francisco Suárez's works in the Vivès edition (R. P. Francisci Suarez e
// Societate Jesu Opera Omnia, Paris, Vivès, 1856-1878, ed. André and Berton,
// 28 volumes, the sixteenth in two parts), OCR'd with surya a volume at a
// time (../latin_pdfs, from archive.org's rpfranciscisuare01suar ...
// rpfranciscisuare28suar; corrected with correct-ocr), imported each a book
// of its own as Bellarmine's are (see core/bellarmine_works.ts and
// cli/commands/import_quaracchi.command.ts, --edition suarez), their pages
// numbered as the edition numbers them, so that citations of it by volume
// and page ("Vivès, XXV, 64") find them. The summaries at the head of his
// numbered paragraphs ("8. Responsum. — ...") are of the text, and kept.
//
// The works in books are cited by book and chapter ("De Legibus, II, c. 6"),
// the Opus de religione by treatise too ("De Religione, tr. 7, lib. 2, c.
// 6"), De gratia's prolegomena by prolegomenon and chapter ("De Gratia,
// proleg. 4, c. 8"); the works in disputations by disputation and section
// ("Metaph. disp. 22, sect. 3", "De Euch. disp. 73, sect. 5"): the
// commentaries on the third part of the Summa (vols. XVII-XXII), the
// Disputationes metaphysicae (XXV-XXVI), the five treatises of vol. IV, the
// treatises on faith, hope and charity (XII), De censuris (XXIII). A work
// over two volumes or more is a book for each, its divisions numbered on
// from the volume before (asRead). Each runs from its first page of text
// (after the volume's title pages and indexes, and its own list of
// disputations) to its last before the next or the volume's indexes. The
// last two volumes are the edition's indexes: not among them. Pure data.
import type { DivisionOptions, DivisionType } from './quaracchi_divisions.ts';
import type { QuaracchiWork } from './quaracchi_works.ts';
import type { CitationPart } from './summa_thml.ts';

export const SUAREZ = 'Suárez, Francisco, 1548-1617';

export const SUAREZ_DIR = '../latin_pdfs';

// A volume's surya results folder (and its archive.org identifier): the
// sixteenth's parts 161 and 162
export const suarezVolume = (volume: string): string => `rpfranciscisuare${ volume }suar`;

const BOOKS: DivisionType[]        = ['book', 'chapter'];
const DISPUTATIONS: DivisionType[] = ['disputation', 'section'];
const TREATISES: DivisionType[]    = ['treatise', 'book', 'chapter'];

// [its id (after "suarez-"), title, volume (as cited: 16 for both its
// parts), its results' volume ("01", "161"), its first and last scans, what
// is added to a scan's number for its page's, how it's divided (by page
// only: null), the parts before its divisions in every place, how its
// divisions are read]
type SuarezWork = [
  string, string, number, string, [number, number], number, DivisionType[] | null,
  (CitationPart[] | undefined)?, DivisionOptions?,
];

// (their lists of disputations and chapters passed over: see
// DivisionOptions; ON, a work's divisions numbered on from the volume before)
const LISTS: DivisionOptions = { indexes: true };
const ON: DivisionOptions    = { ...LISTS, asRead: true };

const suarezWork = ([id, title, volume, results, [firstScan, lastScan], offset, levels, prefix, options]: SuarezWork): QuaracchiWork => ({
  id:        `suarez-${ id }`,
  title,
  author:    SUAREZ,
  volume,
  scans:     [{ results: suarezVolume(results), archive: suarezVolume(results), firstScan, lastScan }],
  numbering: 'arabic',
  pages:     [firstScan + offset, lastScan + offset],
  places:    levels === null
    ? { kind: 'pages' }
    : {
      kind: 'divisions',
      levels,
      ...(prefix === undefined ? {} : { prefix }),
      options: options ?? LISTS,
    },
});

export const SUAREZ_WORKS: QuaracchiWork[] = ([
  // vol. I: De Deo uno et trino
  ['de-divina-substantia', 'De divina substantia ejusque attributis', 1, '01', [39, 272], -38, BOOKS],
  ['de-praedestinatione', 'De praedestinatione et reprobatione', 1, '01', [273, 568], -38, BOOKS],
  ['de-trinitate', 'De sanctissimo Trinitatis mysterio', 1, '01', [569, 860], -38, BOOKS],
  // vol. II-III: De Deo creatore
  ['de-angelis', 'De angelis', 2, '02', [21, 1119], -20, BOOKS],
  ['de-opere-sex-dierum', 'De opere sex dierum', 3, '03', [17, 463], -16, BOOKS],
  ['de-anima', 'De anima', 3, '03', [479, 817], -16, BOOKS],
  // vol. IV: the five treatises on the Prima Secundae
  ['de-ultimo-fine-hominis', 'De ultimo fine hominis', 4, '04', [21, 176], -20, DISPUTATIONS],
  ['de-voluntario-et-involuntario', 'De voluntario et involuntario', 4, '04', [179, 293], -20, DISPUTATIONS],
  ['de-bonitate-et-malitia', 'De bonitate et malitia humanorum actuum', 4, '04', [297, 474], -20, DISPUTATIONS],
  ['de-passionibus-et-habitibus', 'De passionibus et habitibus', 4, '04', [475, 532], -20, DISPUTATIONS],
  ['de-vitiis-et-peccatis', 'De vitiis et peccatis', 4, '04', [535, 648], -20, DISPUTATIONS],
  // vol. V-VI
  ['de-legibus-1', 'De legibus ac Deo legislatore (libri I-V)', 5, '05', [17, 578], -16, BOOKS],
  ['de-legibus-2', 'De legibus ac Deo legislatore (libri VI-X)', 6, '06', [13, 609], -12, BOOKS, undefined, ON],
  // vol. VII-X: De gratia, its prolegomena and twelve books
  ['de-gratia-prolegomena', 'De gratia: prolegomena', 7, '07', [21, 372], -20, ['prolegomenon', 'chapter']],
  ['de-gratia-1', 'De gratia (libri I-II)', 7, '07', [373, 738], -20, BOOKS],
  ['de-gratia-2', 'De gratia (libri III-V)', 8, '08', [17, 699], -16, BOOKS, undefined, ON],
  ['de-gratia-3', 'De gratia (libri VI-XI)', 9, '09', [13, 698], -12, BOOKS, undefined, ON],
  ['de-gratia-4', 'De gratia (liber XII)', 10, '10', [17, 281], -16, BOOKS, undefined, ON],
  [
    'de-vera-intelligentia', 'De vera intelligentia auxilii efficacis', 10, '10', [317, 682], -16,
    ['chapter'],
  ],
  ['de-confessione-epistolari', 'De confessione epistolari (appendix)', 10, '10', [683, 728], -16, null],
  // vol. XI: the Opuscula theologica
  ['de-concursu', 'De concursu, motione et auxilio Dei', 11, '11', [13, 302], -12, BOOKS],
  [
    'de-scientia-futurorum-contingentium', 'De scientia Dei futurorum contingentium', 11, '11', [303, 387], -12,
    BOOKS,
  ],
  ['brevis-resolutio', 'Brevis resolutio quaestionis de concursu et efficaci auxilio Dei', 11, '11', [388, 403], -12, null],
  [
    'de-libertate-divinae-voluntatis', 'De libertate divinae voluntatis', 11, '11', [405, 446], -12,
    DISPUTATIONS,
  ],
  [
    'de-meritis-mortificatis', 'De meritis mortificatis et per poenitentiam reparatis', 11, '11', [448, 525], -12,
    DISPUTATIONS,
  ],
  ['de-justitia-dei', 'De justitia qua Deus reddit praemia meritis et poenas pro peccatis', 11, '11', [527, 594], -12, ['section']],
  // vol. XII: the theological virtues
  ['de-fide', 'De fide theologica', 12, '12', [23, 612], -16, DISPUTATIONS],
  ['de-spe', 'De spe', 12, '12', [614, 647], -16, DISPUTATIONS],
  ['de-caritate', 'De caritate', 12, '12', [650, 779], -16, DISPUTATIONS],
  // vol. XIII-XVI: De virtute et statu religionis, in ten treatises
  ['de-religione-1', 'De virtute et statu religionis (tractatus I-III)', 13, '13', [15, 1031], -14, TREATISES],
  ['de-religione-2', 'De virtute et statu religionis (tractatus IV-VI)', 14, '14', [21, 1199], -20, TREATISES, undefined, ON],
  [
    'de-religione-3', 'De virtute et statu religionis (tractatus VII)', 15, '15', [21, 953], -20, BOOKS,
    [{ type: 'treatise', value: 7 }],
  ],
  [
    'de-religione-4', 'De virtute et statu religionis (tractatus VIII-X)', 16, '161', [21, 668], -20, TREATISES,
    undefined, ON,
  ],
  [
    'de-religione-5', 'De virtute et statu religionis (tractatus X, libri III-XI)', 16, '162', [5, 515], 644,
    BOOKS, [{ type: 'treatise', value: 10 }], ON,
  ],
  // vol. XVII-XXII: the commentaries and disputations on the third part
  // of the Summa
  ['de-incarnatione-1', 'De incarnatione (disputationes I-XXV)', 17, '17', [17, 691], -16, DISPUTATIONS],
  ['de-incarnatione-2', 'De incarnatione (disputationes XXVI-LII)', 18, '18', [17, 684], -16, DISPUTATIONS, undefined, ON],
  ['de-mysteriis-vitae-christi', 'De mysteriis vitae Christi', 19, '19', [21, 1144], -20, DISPUTATIONS],
  [
    'de-sacramentis-1', 'De sacramentis in genere, baptismo, confirmatione et eucharistia', 20, '20', [17, 848], -16,
    DISPUTATIONS,
  ],
  [
    'de-sacramentis-2', 'De eucharistia et missae sacrificio', 21, '21', [17, 967], -16, DISPUTATIONS,
    undefined, ON,
  ],
  [
    'de-poenitentia', 'De poenitentia, extrema unctione et indulgentiis', 22, '22', [20, 1203], -18,
    DISPUTATIONS,
  ],
  // vol. XXIII, in two parts, each numbered from 1
  ['de-censuris-1', 'De censuris (disputationes I-XXIV)', 23, '23', [13, 688], -12, DISPUTATIONS],
  [
    'de-censuris-2', 'De censuris (disputationes XXV-LI)', 23, '23', [695, 1274], -694, DISPUTATIONS,
    undefined, ON,
  ],
  // vol. XXIV
  ['defensio-fidei', 'Defensio fidei catholicae adversus Anglicanae sectae errores', 24, '24', [21, 755], -20, BOOKS],
  // vol. XXV-XXVI
  ['disputationes-metaphysicae-1', 'Disputationes metaphysicae (I-XXVII)', 25, '25', [87, 1047], -86, DISPUTATIONS],
  [
    'disputationes-metaphysicae-2', 'Disputationes metaphysicae (XXVIII-LIV)', 26, '26', [9, 1049], -8,
    DISPUTATIONS, undefined, ON,
  ],
] satisfies SuarezWork[]).map(suarezWork);
