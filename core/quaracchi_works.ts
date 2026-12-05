// St. Bonaventure's works in the Quaracchi edition (Doctoris Seraphici S.
// Bonaventurae Opera Omnia, 1882-1902), OCR'd with surya a volume at a time
// (../latin_pdfs/221_Bonaventura), imported each work a book of its own (see
// cli/commands/import_quaracchi.command.ts): "In Primum Librum Sententiarum"
// rather than "Volume I", its pages numbered as the edition numbers them, so
// that citations of it by volume and page ("I. 643b") find them. A volume's
// prefaces and prolegomena, numbered in Roman numerals apart from its works,
// are a book of their own.
//
// Each work's scans are given by hand (checked against the volumes' running
// heads and title pages): which of a volume's results, from which scan to
// which. A page's number is its scan's plus the number most of the work's
// scans in that results file are numbered past theirs (as the edition's
// numbering reads in their heads: see printed_page_numbers in
// core/book_pages.ts), so a page whose head was misread is numbered all the
// same. Pure functions.
import type { Page, SuryaPage } from '../types.ts';
import type { DivisionOptions, DivisionType } from './quaracchi_divisions.ts';
import type { CitationPart } from './summa_thml.ts';

export const BONAVENTURE = 'Bonaventure, Saint, Cardinal, ca. 1217-1274';

// A volume's surya results folder (and PDF name), in QUARACCHI_DIR's results
export const quaracchiVolume = (volume: string): string => (
  `1221-1274,_Bonaventura,_Doctoris_Seraphici_Opera_Omnia_(Quaracchi)_Vol_${ volume },_LT`
);

// Scans `firstScan` to `lastScan` (surya's page numbers, from 1) of a
// volume's results (quaracchiVolume), and the volume's scans on archive.org
// (Boston College's: its pages are the scans, numbered from 0)
// offset: what is added to a scan's number for its page's, where the run's
// own heads can't say (a title page alone, before a plate); archiveOffset:
// what is added to a scan's number for its scan's on archive.org, when the
// volume there was scanned otherwise (Borgnet's Albert, see
// core/albert_works.ts)
export type QuaracchiScans = {
  results: string, archive?: string, firstScan: number, lastScan: number, offset?: number,
  archiveOffset?: number,
};

// How a work's pages are cited: a book of the Commentary on the Sentences
// (see core/quaracchi_sentences.ts), by the divisions it's cited by,
// outermost first (see core/quaracchi_divisions.ts), or by page only
export type QuaracchiPlaces =
  | { kind: 'sentences', book: number }
  // (prefix: the parts before its divisions in every place, a volume's part
  // of a Summa; options: see core/quaracchi_divisions.ts)
  | { kind: 'divisions', levels: DivisionType[], prefix?: CitationPart[], options?: DivisionOptions }
  | { kind: 'pages' }
  // a volume of Albert's Commentary on the Sentences (core/borgnet_sentences.ts)
  | { kind: 'borgnet-sentences', book: number }
  // a volume of Scotus's commentaries on the Sentences, from the book it
  // begins in to the last it has (core/scotus_sentences.ts)
  // (distinctions: its first, of its first book, and last, of its last)
  | { kind: 'scotus-sentences', book: number, lastBook: number, distinctions: [number, number] };

export type QuaracchiWork = {
  id: string,
  title: string,
  // its author, when not Bonaventure (BONAVENTURE)
  author?: string,
  // its language, when not Latin ("it": Bellarmine's catechism)
  language?: string,
  // the volume, as cited ("I. 643b")
  volume: number,
  scans: QuaracchiScans[],
  numbering: 'arabic' | 'roman',
  // its first and last pages, as numbered (Roman numerals' values)
  pages: [number, number],
  places: QuaracchiPlaces,
};

const ROMAN_VOLUMES = ['I', 'II', 'III', 'IV', 'V', 'VI', 'VII', 'VIII', 'IX', 'X'];

const BOOK_IDS = ['i', 'ii', 'iii', 'iv'];

// A volume of the Commentary on the Sentences (II to IV: one book each, the
// first's volume in two parts is given by hand): its prolegomena, numbered in
// Roman numerals from I (their scans; their last page), and the book (its
// scans, from its page 1; its last page, with its index of questions)
const sentencesVolume = (v: {
  volume: number, results: string, archive: string, ordinal: string,
  front: { title: string, scans: [number, number], pages: number },
  text: { scans: [number, number], pages: number },
}): QuaracchiWork[] => [
  {
    id:        `bonaventure-opera-omnia-${ BOOK_IDS[v.volume - 1] }-prolegomena`,
    title:     `Opera Omnia, Tomus ${ ROMAN_VOLUMES[v.volume - 1] }: ${ v.front.title }`,
    volume:    v.volume,
    scans:     [{ results: quaracchiVolume(v.results), archive: v.archive, firstScan: v.front.scans[0], lastScan: v.front.scans[1] }],
    numbering: 'roman',
    pages:     [1, v.front.pages],
    places:    { kind: 'pages' },
  },
  {
    id:        `bonaventure-in-${ BOOK_IDS[v.volume - 1] }-sententiarum`,
    title:     `In ${ v.ordinal } Librum Sententiarum`,
    volume:    v.volume,
    scans:     [{ results: quaracchiVolume(v.results), archive: v.archive, firstScan: v.text.scans[0], lastScan: v.text.scans[1] }],
    numbering: 'arabic',
    pages:     [1, v.text.pages],
    places:    { kind: 'sentences', book: v.volume },
  },
];

// A volume's works: [its id (after "bonaventure-"), title, its first and
// last scan (or runs of them, with their offsets where they must be given:
// a plate left out), first and last page, its numbering, the divisions it's
// cited by (null: by page only)]
type Runs       = [number, number] | [number, number, number?][];
type VolumeWork = [string, string, Runs, [number, number], QuaracchiWork['numbering'], DivisionType[] | null];

const runsOf = (runs: Runs): [number, number, number?][] => (
  typeof runs[0] === 'number' ? [runs as [number, number]] : runs as [number, number, number?][]
);

const volumeWorks = (volume: number, results: string, archive: string, works: VolumeWork[]): QuaracchiWork[] => (
  works.map(([id, title, scans, pages, numbering, levels]) => ({
    id:     `bonaventure-${ id }`,
    title,
    volume,
    scans:  runsOf(scans).map(([firstScan, lastScan, offset]) => ({
      results: quaracchiVolume(results), archive, firstScan, lastScan, ...(offset === undefined ? {} : { offset }),
    })),
    numbering,
    pages,
    places: levels === null ? { kind: 'pages' } : { kind: 'divisions', levels },
  }))
);

export const QUARACCHI_WORKS: QuaracchiWork[] = [
  {
    id:        'bonaventure-opera-omnia-i-praefatio',
    title:     'Opera Omnia, Tomus I: Praefatio Generalis et Prolegomena in Primum Librum Sententiarum',
    volume:    1,
    scans:     [{ results: quaracchiVolume('01_(1)'), archive: 'doctorisseraphic11bona', firstScan: 15, lastScan: 102 }],
    numbering: 'roman',
    pages:     [1, 88],
    places:    { kind: 'pages' },
  },
  {
    id:        'bonaventure-in-i-sententiarum',
    title:     'In Primum Librum Sententiarum',
    volume:    1,
    scans:     [
      { results: quaracchiVolume('01_(1)'), archive: 'doctorisseraphic11bona', firstScan: 103, lastScan: 518 },
      { results: quaracchiVolume('01_(2)'), archive: 'doctorisseraphic12bona', firstScan: 7, lastScan: 460 },
    ],
    numbering: 'arabic',
    pages:     [1, 870],
    places:    { kind: 'sentences', book: 1 },
  },
  ...sentencesVolume({
    volume:  2,
    results: '02',
    archive: 'doctorisseraphic02bona',
    ordinal: 'Secundum',
    front:   { title: 'Prolegomena in Secundum Librum Sententiarum', scans: [11, 22], pages: 12 },
    text:    { scans: [23, 1048], pages: 1026 },
  }),
  ...sentencesVolume({
    volume:  3,
    results: '03',
    archive: 'doctorisseraphic03bona',
    ordinal: 'Tertium',
    front:   { title: 'Epistola Leonis XIII et Prolegomena in Tertium Librum Sententiarum', scans: [13, 22], pages: 10 },
    text:    { scans: [23, 927], pages: 905 },
  }),
  ...sentencesVolume({
    volume:  4,
    results: '04',
    archive: 'doctorisseraphic04bona',
    ordinal: 'Quartum',
    front:   { title: 'Prolegomena in Quartum Librum Sententiarum', scans: [13, 20], pages: 8 },
    text:    { scans: [21, 1087], pages: 1067 },
  }),
  // Tomus V: Opuscula theologica
  ...volumeWorks(5, '05', 'doctorisseraphic05bona', [
    ['opera-omnia-v-prolegomena', 'Opera Omnia, Tomus V: Prolegomena in Quintum Tomum', [11, 76], [1, 66], 'roman', null],
    ['quaestiones-de-scientia-christi', 'Quaestiones Disputatae de Scientia Christi', [77, 120], [1, 44], 'arabic', ['question']],
    ['quaestiones-de-mysterio-trinitatis', 'Quaestiones Disputatae de Mysterio Trinitatis', [121, 192], [45, 116], 'arabic', ['question', 'article']],
    ['quaestiones-de-perfectione-evangelica', 'Quaestiones Disputatae de Perfectione Evangelica', [193, 274], [117, 198], 'arabic', ['question', 'article']],
    ['breviloquium', 'Breviloquium', [275, 368], [199, 292], 'arabic', ['part', 'chapter']],
    ['itinerarium-mentis-in-deum', 'Itinerarium Mentis in Deum', [369, 392], [293, 316], 'arabic', ['chapter']],
    ['de-reductione-artium-ad-theologiam', 'De Reductione Artium ad Theologiam', [393, 402], [317, 326], 'arabic', null],
    ['collationes-in-hexaemeron', 'Collationes in Hexaemeron', [403, 530], [327, 454], 'arabic', ['collation']],
    ['collationes-de-septem-donis', 'Collationes de Septem Donis Spiritus Sancti', [531, 580], [455, 504], 'arabic', ['collation']],
    ['collationes-de-decem-praeceptis', 'Collationes de Decem Praeceptis', [581, 608], [505, 532], 'arabic', ['collation']],
    ['sermones-selecti-de-rebus-theologicis', 'Sermones Selecti de Rebus Theologicis', [609, 656], [533, 580], 'arabic', ['sermon']],
    ['opera-omnia-v-indices', 'Opera Omnia, Tomus V: Indices', [657, 689], [581, 613], 'arabic', null],
  ]),
  // Tomus VI: Commentarii in Sacram Scripturam
  ...volumeWorks(6, '06', 'doctorisseraphic06bona', [
    ['opera-omnia-vi-prolegomena', 'Opera Omnia, Tomus VI: Prolegomena in Sextum Tomum', [15, 42], [1, 28], 'roman', null],
    ['commentarius-in-ecclesiasten', 'Commentarius in Ecclesiasten', [43, 146], [1, 104], 'arabic', ['chapter']],
    ['commentarius-in-librum-sapientiae', 'Commentarius in Librum Sapientiae', [147, 278], [105, 236], 'arabic', ['chapter']],
    ['commentarius-in-evangelium-ioannis', 'Commentarius in Evangelium S. Ioannis', [279, 574], [237, 532], 'arabic', ['chapter']],
    ['collationes-in-evangelium-ioannis', 'Collationes in Evangelium S. Ioannis', [575, 676], [533, 634], 'arabic', ['chapter', 'collation']],
    ['opera-omnia-vi-index', 'Opera Omnia, Tomus VI: Index', [677, 682], [635, 640], 'arabic', null],
  ]),
  // Tomus VII: Commentarius in Evangelium S. Lucae
  ...volumeWorks(7, '07', 'doctorisseraphic07bona', [
    ['opera-omnia-vii-prolegomena', 'Opera Omnia, Tomus VII: Prolegomena in Septimum Tomum', [13, 26], [7, 20], 'roman', null],
    ['commentarius-in-evangelium-lucae', 'Commentarius in Evangelium S. Lucae', [27, 630], [1, 604], 'arabic', ['chapter']],
    ['expositio-threnorum', 'Expositio Threnorum Ieremiae Prophetae', [631, 677], [605, 651], 'arabic', ['chapter']],
    ['expositio-orationis-dominicae', 'Expositio Orationis Dominicae', [678, 682], [652, 656], 'arabic', null],
    ['opera-omnia-vii-indices', 'Opera Omnia, Tomus VII: Indices in Commentarios S. Scripturae', [683, 883], [657, 857], 'arabic', null],
  ]),
  // Tomus VIII: Opuscula mystica, ad Ordinem spectantia, dubia
  ...volumeWorks(8, '08', 'doctorisseraphic08bona', [
    ['opera-omnia-viii-prolegomena', 'Opera Omnia, Tomus VIII: Prolegomena in Octavum Tomum', [13, 130], [7, 124], 'roman', null],
    ['de-triplici-via', 'De Triplici Via, alias Incendium Amoris', [131, 157], [1, 27], 'arabic', ['chapter']],
    ['soliloquium', 'Soliloquium de Quatuor Mentalibus Exercitiis', [158, 197], [28, 67], 'arabic', ['chapter']],
    // its plate (the tree of life) left out, scans 199 and 200
    ['lignum-vitae', 'Lignum Vitae', [[198, 198, -130], [201, 219]], [68, 87], 'arabic', null],
    ['de-quinque-festivitatibus-pueri-iesu', 'De Quinque Festivitatibus Pueri Iesu', [220, 230], [88, 98], 'arabic', null],
    ['de-praeparatione-ad-missam', 'Tractatus de Praeparatione ad Missam', [231, 238], [99, 106], 'arabic', ['chapter']],
    ['de-perfectione-vitae-ad-sorores', 'De Perfectione Vitae ad Sorores', [239, 259], [107, 127], 'arabic', ['chapter']],
    ['de-regimine-animae', 'De Regimine Animae', [260, 262], [128, 130], 'arabic', null],
    ['de-sex-alis-seraphim', 'De Sex Alis Seraphim', [263, 283], [131, 151], 'arabic', ['chapter']],
    ['officium-de-passione-domini', 'Officium de Passione Domini', [284, 290], [152, 158], 'arabic', null],
    ['vitis-mystica', 'Vitis Mystica, seu Tractatus de Passione Domini', [291, 362], [159, 230], 'arabic', ['chapter']],
    ['apologia-pauperum', 'Apologia Pauperum contra Calumniatorem', [363, 462], [231, 330], 'arabic', ['chapter']],
    ['epistola-de-tribus-quaestionibus', 'Epistola de Tribus Quaestionibus ad Magistrum Innominatum', [463, 468], [331, 336], 'arabic', null],
    ['determinationes-quaestionum-circa-regulam', 'Determinationes Quaestionum circa Regulam Fratrum Minorum', [469, 506], [337, 374], 'arabic', ['part', 'question']],
    ['quare-fratres-minores-praedicent', 'Quare Fratres Minores Praedicent et Confessiones Audiant', [507, 517], [375, 385], 'arabic', null],
    ['epistola-de-sandaliis-apostolorum', 'Epistola de Sandaliis Apostolorum', [518, 522], [386, 390], 'arabic', null],
    ['expositio-super-regulam-fratrum-minorum', 'Expositio super Regulam Fratrum Minorum', [523, 569], [391, 437], 'arabic', ['chapter']],
    ['sermo-super-regulam-fratrum-minorum', 'Sermo super Regulam Fratrum Minorum', [570, 580], [438, 448], 'arabic', null],
    ['constitutiones-narbonenses', 'Constitutiones Generales Narbonenses', [581, 599], [449, 467], 'arabic', null],
    ['epistolae-officiales', 'Epistolae Officiales', [600, 606], [468, 474], 'arabic', null],
    ['regula-novitiorum', 'Regula Novitiorum', [607, 622], [475, 490], 'arabic', ['chapter']],
    ['epistola-de-xxv-memorialibus', 'Epistola continens Viginti Quinque Memorialia', [623, 630], [491, 498], 'arabic', null],
    ['epistola-de-imitatione-christi', 'Epistola de Imitatione Christi', [631, 635], [499, 503], 'arabic', null],
    ['legenda-maior-sancti-francisci', 'Legenda Maior Sancti Francisci', [636, 696], [504, 564], 'arabic', ['chapter']],
    ['legenda-minor-sancti-francisci', 'Legenda Minor Sancti Francisci', [697, 712], [565, 580], 'arabic', null],
    ['speculum-disciplinae', 'Speculum Disciplinae (dubium)', [713, 754], [581, 622], 'arabic', ['part', 'chapter']],
    ['speculum-conscientiae', 'Speculum Conscientiae, alias Speculum Animae (dubium)', [755, 777], [623, 645], 'arabic', ['chapter']],
    ['summa-de-gradibus-virtutum', 'Summa de Gradibus Virtutum (dubium)', [778, 786], [646, 654], 'arabic', ['chapter']],
    ['collatio-de-contemptu-saeculi', 'Collatio de Contemptu Saeculi (dubium)', [787, 789], [655, 657], 'arabic', null],
    ['compendium-de-virtute-humilitatis', 'Compendium de Virtute Humilitatis (dubium)', [790, 794], [658, 662], 'arabic', null],
    ['epistola-ad-quendam-novitium', 'Epistola ad Quendam Novitium (dubium)', [795, 798], [663, 666], 'arabic', null],
    ['rhythmica', 'Rhythmica (dubia)', [799, 810], [667, 678], 'arabic', null],
    ['opera-omnia-viii-index', 'Opera Omnia, Tomus VIII: Indices', [811, 890], [679, 758], 'arabic', null],
  ]),
  // Tomus IX: Sermones (cited by page: each feast's sermons are numbered from
  // I). Pages XIV and XV of the prolegomena aren't among the scans.
  ...volumeWorks(9, '09', 'doctorisseraphic09bona', [
    ['opera-omnia-ix-prolegomena', 'Opera Omnia, Tomus IX: Praefatio et Prolegomena in Nonum Tomum', [[13, 19, -6], [20, 28, -4]], [7, 24], 'roman', null],
    ['ars-concionandi', 'Ars Concionandi', [29, 50], [1, 22], 'arabic', null],
    ['sermones-de-tempore', 'Sermones de Tempore', [51, 490], [23, 462], 'arabic', null],
    ['sermones-de-sanctis', 'Sermones de Sanctis', [491, 660], [463, 632], 'arabic', null],
    ['sermones-de-beata-virgine-maria', 'Sermones de B. Virgine Maria', [661, 750], [633, 722], 'arabic', null],
    ['sermones-de-diversis', 'Sermones de Diversis', [751, 760], [723, 732], 'arabic', null],
    ['opera-omnia-ix-indices', 'Opera Omnia, Tomus IX: Indices', [761, 781], [733, 753], 'arabic', null],
  ]),
  // Tomus X: Dissertationes, Indices generales. Its pages 122 and 123 aren't
  // among the scans, and 144 and 145 are twice (scans 158 and 159 left out).
  ...volumeWorks(10, '10', 'doctorisseraphic10bona', [
    ['dissertationes-de-scriptis-et-vita', 'Dissertationes de Scriptis et Vita S. Bonaventurae', [15, 87], [1, 73], 'arabic', null],
    ['opera-omnia-x-indices', 'Opera Omnia, Tomus X: Indices Generales', [[89, 135, -14], [136, 157, -12], [160, 291, -14]], [75, 277], 'arabic', null],
  ]),
];

const ROMAN: [number, string][] = [
  [100, 'C'], [90, 'XC'], [50, 'L'], [40, 'XL'], [10, 'X'], [9, 'IX'], [5, 'V'], [4, 'IV'], [1, 'I'],
];

export const toRoman = (n: number): string => {
  let rest = n;
  return ROMAN.reduce((out, [value, numeral]) => {
    let s = out;
    while (rest >= value) {
      s    += numeral;
      rest -= value;
    }
    return s;
  }, '');
};

const romanValue = (numeral: string): number | null => (
  /^[IVXLC]+$/i.test(numeral)
    ? [...numeral.toUpperCase()].reduce((sum, l, i, all) => {
        const value: Record<string, number> = { I: 1, V: 5, X: 10, L: 50, C: 100 };
        const v                             = value[l]!;
        return sum + (v < (value[all[i + 1] ?? ''] ?? 0) ? -v : v);
      }, 0)
    : null
);

// How much is added to a scan's number for its page's: the commonest
// difference among the scans whose number was read (in the numbering given)
export const scanOffset = (pages: Page[], numbering: QuaracchiWork['numbering']): number | null => {
  const counts = new Map<number, number>();
  for (const p of pages) {
    const read = numbering === 'arabic'
      ? (/^\d+$/.test(p.printedPageNumber) ? Number(p.printedPageNumber) : null)
      : romanValue(p.printedPageNumber);
    if (read !== null) {
      counts.set(read - p.pageNumber, (counts.get(read - p.pageNumber) ?? 0) + 1);
    }
  }
  return [...counts].sort((a, b) => b[1] - a[1])[0]?.[0] ?? null;
};

// A work's pages, numbered as the edition numbers them (see the top), from
// its volumes' pages (built from their results, by scan: pageNumber the
// scan's); and the scan of each page, by its number. An error when a work's
// scans aren't there or aren't numbered as it says.
export const workPages = (
  work: QuaracchiWork, volumes: Map<string, Page[]>,
): { pages: Page[], scanOf: Map<number, { results: string, scan: number }> } => {
  const pages: Page[] = [];
  const scanOf        = new Map<number, { results: string, scan: number }>();

  for (const part of work.scans) {
    const own    = (volumes.get(part.results) ?? [])
      .filter((p) => p.pageNumber >= part.firstScan && p.pageNumber <= part.lastScan);
    const offset = part.offset ?? scanOffset(own, work.numbering);
    if (own.length !== part.lastScan - part.firstScan + 1 || offset === null) {
      throw new Error(`${ work.id }: scans ${ part.firstScan }-${ part.lastScan } of ${ part.results } aren't there or numbered`);
    }

    for (const p of own) {
      const n = p.pageNumber + offset;
      pages.push({ ...p, pageNumber: n, printedPageNumber: work.numbering === 'arabic' ? String(n) : toRoman(n) });
      scanOf.set(n, { results: part.results, scan: p.pageNumber });
    }
  }

  const [first, last] = work.pages;
  if (pages[0]?.pageNumber !== first || pages.at(-1)?.pageNumber !== last || scanOf.size !== pages.length) {
    throw new Error(`${ work.id }: its pages are ${ pages[0]?.pageNumber }-${ pages.at(-1)?.pageNumber } `
      + `(${ pages.length }, ${ scanOf.size } numbers), not ${ first }-${ last }`);
  }
  return { pages, scanOf };
};

// A footnote's first block begins with its number ("<sup>3</sup> Vat. ...")
const NUMBERED = /^\s*(?:<p>)?\s*<sup>\s*\d+\s*<\/sup>/;

// A page with its footnotes labelled Footnote: surya labels many Text. The
// footnotes are those blocks at or below the first in the page's lower half
// either labelled Footnote or beginning with a footnote's number (they're
// under a rule across the page, below both columns' text)
export const withFootnotes = (page: SuryaPage): SuryaPage => {
  const height = page.image_bbox[3];
  const tops   = page.blocks
    .filter((b) => b.bbox[1] > height / 2 && (b.label === 'Footnote' || NUMBERED.test(b.html)))
    .map((b) => b.bbox[1]);
  const top    = tops.length > 0 ? Math.min(...tops) - 3 : Infinity;

  return {
    ...page,
    blocks: page.blocks.map((b) => (
      b.label === 'Text' && b.bbox[1] >= top ? { ...b, label: 'Footnote' } : b
    )),
  };
};

// Where a work is on archive.org: its first page there (from which its other
// pages follow on, see web/src/core/source_link.ts), when its scans are all
// one item's; else a search for its items; nowhere, when it isn't there (a
// volume scanned elsewhere: Bellarmine's, see core/bellarmine_works.ts)
export const archiveUrl = (work: QuaracchiWork): string | undefined => {
  const items = [...new Set(work.scans.flatMap((s) => (s.archive === undefined ? [] : [s.archive])))];
  if (items.length === 0) {
    return undefined;
  }
  else if (items.length === 1) {
    return `https://archive.org/details/${ items[0] }/page/n${ work.scans[0]!.firstScan - 1 + (work.scans[0]!.archiveOffset ?? 0) }`;
  }
  else {
    return `https://archive.org/search?query=${ items.map((i) => `identifier%3A${ i }`).join('+OR+') }`;
  }
};

// The work a volume's page (as numbered) is in, of these works
export const workAt = (
  works: QuaracchiWork[], volume: number, page: number,
): QuaracchiWork | undefined => works.find((w) => (
  w.volume === volume && w.numbering === 'arabic' && page >= w.pages[0] && page <= w.pages[1]
));

