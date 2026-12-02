import { describe, expect, it } from '@jest/globals';
import { divisionHeading, divisionPlaces } from './quaracchi_divisions.ts';
import type { Page } from '../types.ts';

const page = (pageNumber: number, ...blocks: string[]): Page => ({
  pageNumber,
  printedPageNumber: String(pageNumber),
  blocks:            blocks.map((text) => (text.startsWith('#')
    ? { label: 'SectionHeader', html: text.slice(1), bbox: [0, 0, 500, 10] }
    : { label: 'Text', html: text, bbox: [0, 10, 500, 20] })),
} as unknown as Page);

const TEXT = 'Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor.';

const show = (rows: { pageNumber: number, parts: { type: string, value: number }[] }[]) => rows.map((r) => (
  `${ r.pageNumber }: ${ r.parts.map((p) => `${ p.type } ${ p.value }`).join(', ') }`
));

describe('divisionHeading', () => {
  it('reads the headings printed in capitals, their numerals', () => {
    expect(divisionHeading({ label: 'SectionHeader', html: 'PARS QUINTA.' })).toEqual({ kind: 'part', only: false, read: 5 });
    expect(divisionHeading({ label: 'SectionHeader', html: 'COLLATIO· XXII.' })).toEqual({ kind: 'collation', only: false, read: 22 });
    expect(divisionHeading({ label: 'Text', html: 'CAP. VII.' })).toEqual({ kind: 'chapter', only: false, read: 7 });
    expect(divisionHeading({ label: 'Text', html: 'Pars I.' })).toBeUndefined();
    expect(divisionHeading({ label: 'SectionHeader', html: 'QUAESTIONES DISPUTATAE DE SCIENTIA CHRISTI' })).toBeUndefined();
    expect(divisionHeading({ label: 'PageHeader', html: 'SERMO I.' })).toBeUndefined();
  });

  it('reads neuter ordinals, and headings spaced out or accented as OCR reads them', () => {
    expect(divisionHeading({ label: 'SectionHeader', html: 'CAPUT PRIMUM' })).toEqual({ kind: 'chapter', only: false, read: 1 });
    expect(divisionHeading({ label: 'SectionHeader', html: 'C A P U T XIII.' })).toEqual({ kind: 'chapter', only: false, read: 13 });
    expect(divisionHeading({ label: 'SectionHeader', html: 'CAPÚT II.' })).toEqual({ kind: 'chapter', only: false, read: 2 });
    expect(divisionHeading({ label: 'SectionHeader', html: 'LIBER UNICUS' })).toEqual({ kind: 'book', only: true, read: 1 });
  });
});

describe('divisionPlaces', () => {
  it('reads a prologue, then parts and chapters, passing over the list of chapters', () => {
    const rows = divisionPlaces(['part', 'chapter'], [
      page(1, '#PROLOGUS SANCTI BONAVENTURAE IN BREVILOQUIUM', TEXT),
      page(2, '#EXPLICIT PROLOGUS.', '#INCIPIUNT CAPITULA BREVILOQUII.', 'Pars I.', 'Cap. I. De Trinitate.'),
      page(3, '#PARS PRIMA.', '#CAP. I.', TEXT, '#CAP. II.', TEXT),
      page(4, TEXT, '#PARS SECUNDA.', '#CAP. I', TEXT),
    ]);
    expect(show(rows)).toEqual([
      '1: prologue 1',
      '3: part 1, chapter 1', '3: part 1, chapter 2',
      '4: part 1, chapter 2', '4: part 2, chapter 1',
    ]);
  });

  it('takes the numeral read a little past the next, a heading missed', () => {
    const rows = divisionPlaces(['collation'], [
      page(1, '#COLLATIO I.', TEXT), page(2, '#COLLATIO III.', TEXT), page(3, '#COLLATIO LXVII.', TEXT),
    ]);
    expect(show(rows)).toEqual(['1: collation 1', '2: collation 3', '3: collation 4']);
  });

  it('puts an article before its question\'s heading in the first question', () => {
    const rows = divisionPlaces(['question', 'article'], [page(1, '#ARTICULUS I.', TEXT, '#QUAESTIO II.', '#ARTICULUS I.', TEXT)]);
    expect(show(rows)).toEqual(['1: question 1, article 1', '1: question 2, article 1']);
  });
});

describe('divisionHeading, chapters as OCR reads them', () => {
  it('reads "CAPITULEM. V." and a chapter heading without its numeral', () => {
    expect(divisionHeading({ label: 'SectionHeader', html: 'CAPITULEM. V.' })).toEqual({ kind: 'chapter', only: false, read: 5 });
    expect(divisionHeading({ label: 'SectionHeader', html: 'CAPITULUM.' })).toEqual({ kind: 'chapter', only: false, read: null });
    expect(divisionHeading({ label: 'SectionHeader', html: 'CAPITULUM I. In principio erat Verbum' }))
      .toEqual({ kind: 'chapter', only: false, read: 1 });
  });
});

describe('divisionPlaces, chapters from the running heads', () => {
  it('begins a chapter whose heading OCR missed where the running head names it', () => {
    const head = (pageNumber: number, h: string, ...blocks: string[]) => {
      const p = page(pageNumber, ...blocks);
      return { ...p, blocks: [{ label: 'PageHeader', html: h, bbox: [0, 0, 500, 5] }, ...p.blocks] } as Page;
    };
    const rows = divisionPlaces(['chapter'], [
      head(1, 'COMMENT. IN SAPIENTIAM C. I.', '#PROLOGUS.', TEXT),
      head(2, 'COMMENT. IN SAPIENTIAM C. I.', TEXT),
      head(3, 'COMMENT. IN SAPIENTIAM C. II.', TEXT),
      head(4, 'COMMENT. IN SAPIENTIAM C. II.', TEXT, '#CAPITULIM III.', TEXT),
    ]);
    expect(show(rows)).toEqual(['1: prologue 1', '2: chapter 1', '3: chapter 2', '4: chapter 2', '4: chapter 3']);
    expect(divisionHeading({ label: 'SectionHeader', html: 'CAPITULA SECUNDI LIBRI.' })).toBeUndefined();
  });
});

describe('divisionHeading, in brackets', () => {
  it('reads a heading in brackets', () => {
    expect(divisionHeading({ label: 'SectionHeader', html: '(CAPITULUM II.)' })).toEqual({ kind: 'chapter', only: false, read: 2 });
  });
});

describe('divisionPlaces, additamenta', () => {
  it('ends the work\'s divisions at an appendix of other versions', () => {
    const rows = divisionPlaces(['chapter'], [
      page(1, '#CAPITULUM XXIV.', TEXT), page(2, '#ADDITAMENTUM I.', TEXT, '#CAPUT XI.', TEXT),
    ]);
    expect(show(rows)).toEqual(['1: chapter 1']);
  });
});

describe('divisionHeading, books and treatises', () => {
  it('reads a book\'s numeral run into its title, not a running head', () => {
    const read = (html: string) => divisionHeading({ label: 'SectionHeader', html });
    expect(read('LIBER IIDE PRÆDICAMENTIS.')).toEqual({ kind: 'book', only: false, read: 2 });
    expect(read('LIBER PRIMUSPOSTERIORUM ANALYTICORUM')).toEqual({ kind: 'book', only: false, read: 1 });
    expect(read('DE SOMNO ET VIGILIALIBER SECUNDUS')).toEqual({ kind: 'book', only: false, read: 2 });
    expect(read('TRACTATUS PRIMUS.')).toEqual({ kind: 'treatise', only: false, read: 1 });
    ['LIBERDE SEX PRINCIPIIS.', 'LIBER VEGETABILIUM', 'DE LIBERTATE ET VOLUNTATE', 'LIBER II DE ANIMA, TRACT. IV']
      .forEach((html) => expect(read(html)).toBeUndefined());
  });
});

describe('divisionPlaces, books and treatises', () => {
  const head = (pageNumber: number, h: string, ...blocks: string[]) => {
    const p = page(pageNumber, ...blocks);
    return { ...p, blocks: [{ label: 'PageHeader', html: h, bbox: [0, 0, 500, 5] }, ...p.blocks] } as Page;
  };

  it('begins a book and treatise whose headings OCR missed where the running heads name them', () => {
    const rows = divisionPlaces(['book', 'treatise', 'chapter'], [
      page(1, '#LIBER PRIMUS', '#TRACTATUS I', '#CAPUT I.', TEXT),
      head(2, 'LIBER I ETHICORUM, TRACT. I', TEXT),
      head(3, 'LIBER II ETHICORUM, TRACT. I', TEXT, '#CAPUT II.', TEXT),
      head(4, 'LIBER II ETHICORUM, TRACT. I', TEXT),
    ]);
    expect(show(rows)).toEqual([
      '1: book 1, treatise 1, chapter 1', '2: book 1, treatise 1, chapter 1', '3: book 2, treatise 1',
      '3: book 2, treatise 1, chapter 2', '4: book 2, treatise 1, chapter 2',
    ]);
  });

  it('begins a book whose heading OCR missed where the running heads name it in words', () => {
    const rows = divisionPlaces(['book', 'chapter'], [
      page(1, '#LIBER PRIMUS', '#CAPUT PRIMUM', TEXT),
      head(2, 'LIBER PRIMUS | 2', TEXT),
      head(3, '3 | DE CHRISTI ANIMA', TEXT, '#CAPUT II.', TEXT),
      head(4, 'LIBER SECUNDUS | 4', TEXT),
      head(5, '5 | DE CHRISTI ANIMA', TEXT),
      head(6, 'LIBER SECUNDUS | 6', TEXT),
    ]);
    expect(show(rows)).toEqual([
      '1: book 1, chapter 1', '2: book 1, chapter 1', '3: book 1, chapter 1', '3: book 1, chapter 2',
      '4: book 2', '5: book 2', '6: book 2',
    ]);
  });

  it('numbers a volume\'s first book as its running head names it', () => {
    const rows = divisionPlaces(['book', 'treatise', 'chapter'], [
      head(1, 'LIB. XIII DE ANIMALIBUS, TRACT. I', '#TRACTATUS I', '#CAPUT I.', TEXT),
      head(2, 'LIB. XIII DE ANIMALIBUS, TRACT. I', TEXT),
    ], { asRead: true });
    expect(show(rows)).toEqual(['1: book 13, treatise 1, chapter 1', '2: book 13, treatise 1, chapter 1']);
  });

  it('takes a chapter read after the next on its page as the one before', () => {
    const rows = divisionPlaces(['chapter'], [
      page(1, '#CAPUT I.', TEXT), page(2, '#CAPUT III.', TEXT, '#CAPUT II.', TEXT, '#CAPUT IV.', TEXT),
    ]);
    expect(show(rows)).toEqual(['1: chapter 1', '2: chapter 3', '2: chapter 2', '2: chapter 4']);
  });
});
