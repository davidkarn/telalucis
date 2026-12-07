import { describe, expect, it } from '@jest/globals';
import { SUAREZ_AUTHOR, suarezPlace, suarezPlaceOf, suarezWorkNamed, vivesPlace } from './suarez_citations.ts';
import { SUAREZ_WORKS } from './suarez_works.ts';
import type { CitationPart } from './summa_thml.ts';

const at = (...values: [string, number][]): { parts: CitationPart[] } => ({
  parts: values.map(([type, value]) => ({ type, value })),
});

// Each work's pages' places, a few of them
const PAGES: Record<string, { parts: CitationPart[] }[]> = {
  'suarez-disputationes-metaphysicae-1': [at(['disputation', 22], ['section', 3]), at(['disputation', 7], ['section', 1])],
  'suarez-disputationes-metaphysicae-2': [at(['disputation', 30]), at(['disputation', 48], ['section', 2])],
  'suarez-de-legibus-1':                 [at(['book', 2], ['chapter', 6]), at(['book', 3], ['chapter', 2])],
  'suarez-de-legibus-2':                 [at(['book', 7], ['chapter', 3])],
  'suarez-de-angelis':                   [at(['book', 8], ['chapter', 12]), at(['book', 6], ['chapter', 17])],
  'suarez-de-gratia-1':                  [at(['book', 1], ['chapter', 8])],
  'suarez-de-gratia-prolegomena':        [at(['prolegomenon', 4], ['chapter', 8])],
  'suarez-de-religione-1':               [at(['treatise', 3], ['book', 1], ['chapter', 4])],
  'suarez-de-religione-2':               [at(['treatise', 6], ['book', 4], ['chapter', 8])],
  'suarez-de-religione-3':               [at(['treatise', 7], ['book', 2], ['chapter', 6])],
  'suarez-de-sacramentis-1':             [at(['disputation', 15], ['section', 3])],
  'suarez-de-sacramentis-2':             [at(['disputation', 73], ['section', 5]), at(['disputation', 86], ['section', 1])],
  'suarez-de-fide':                      [at(['disputation', 18], ['section', 2])],
  'suarez-de-praedestinatione':          [at(['book', 5], ['chapter', 8])],
  'suarez-de-mysteriis-vitae-christi':   [at(['disputation', 18], ['section', 4])],
};

const place = (title: string, location: string, raw = '', author = 'Suarez') => {
  const found = suarezPlace({ author, title, location, raw }, SUAREZ_WORKS, (id) => PAGES[id] ?? []);
  return found === undefined
    ? undefined
    : `${ found.bookId.replace('suarez-', '') }: ${ found.places[0]!.map((p) => `${ p.type } ${ p.value }`).join(', ') }`;
};

describe('SUAREZ_AUTHOR', () => {
  it('names Suárez as citations do', () => {
    ['Suarez', 'Suárez', 'F. Suarez', 'Suares', 'Suar.', 'Franciscus Suarius']
      .forEach((name) => expect(SUAREZ_AUTHOR.test(name)).toBe(true));
    expect(SUAREZ_AUTHOR.test('Suarda')).toBe(false);
  });
});

describe('suarezPlaceOf', () => {
  it('reads numerals labelled and not, in the levels\' order, to a paragraph\'s', () => {
    const show = (text: string, levels: string[]) => suarezPlaceOf(text, levels as never)
      .map((p) => `${ p.type } ${ p.value }`).join(', ');
    expect(show('lib. 2, c. 6, n. 7', ['book', 'chapter'])).toBe('book 2, chapter 6');
    expect(show('II, c. 6, n. 2 f.', ['book', 'chapter'])).toBe('book 2, chapter 6');
    expect(show('VIII, 12', ['book', 'chapter'])).toBe('book 8, chapter 12');
    expect(show('I, 8, 46', ['book', 'chapter'])).toBe('book 1, chapter 8');
    expect(show('D. 49 s. 5 n. 10', ['disputation', 'section'])).toBe('disputation 49, section 5');
    expect(show('disp. XVIII, s. 2, n. 8', ['disputation', 'section'])).toBe('disputation 18, section 2');
    expect(show('III, l. 1, c. 4, n. 10', ['treatise', 'book', 'chapter'])).toBe('treatise 3, book 1, chapter 4');
    expect(show('Bk. II, ch. vii, nn. 3-6, p. 236', ['book', 'chapter'])).toBe('book 2, chapter 7');
    expect(show('Q. LXXX, Art. XI, # 3', ['disputation', 'section'])).toBe('');
  });
});

describe('vivesPlace', () => {
  it('reads a volume and page after the edition\'s name', () => {
    expect(vivesPlace('Opera Omnia (Paris: Vivès, 1856), XXV, 64')).toEqual({ volume: 25, page: 64 });
    expect(vivesPlace('Summa Theologiae (Paris, 1858), I, 634')).toBeUndefined();
    expect(vivesPlace('ed. Vivès, t. 4, p. 312')).toEqual({ volume: 4, page: 312 });
    expect(vivesPlace('Opera (Vivès) XXV, 64')).toEqual({ volume: 25, page: 64 });
    expect(vivesPlace('De Legibus, II, c. 6')).toBeUndefined();
  });
});

describe('suarezPlace', () => {
  it('finds a disputation in the volume of the work that has it', () => {
    expect(place('Disputationes metaphysicae', 'disp. 22, sect. 3, n. 10')).toBe('disputationes-metaphysicae-1: disputation 22, section 3');
    expect(place('Metaph.', 'disp. 48, sect. 2. n. 2')).toBe('disputationes-metaphysicae-2: disputation 48, section 2');
    expect(place('Disp. Met.', '30, 31')).toBe('disputationes-metaphysicae-2: disputation 30');
    expect(place('', '', 'Suarez, De Euch. disp. 73, Sec. 5, n. 2, etc.')).toBe('de-sacramentis-2: disputation 73, section 5');
    expect(place('', '', 'The argument is developed by Suarez, De Sacram., disp. 15, sect. 3, n. 3.'))
      .toBe('de-sacramentis-1: disputation 15, section 3');
    expect(place('De Myst. Vitae Christi', 'disp. 18, sect. 4, n. 8')).toBe('de-mysteriis-vitae-christi: disputation 18, section 4');
    expect(place('De Fide', 'disp. XVIII, s. 2, n. 8')).toBe('de-fide: disputation 18, section 2');
  });

  it('finds a book and chapter', () => {
    expect(place('De Legibus ac Deo Legislatore', 'II, c. 6, n. 2 f.')).toBe('de-legibus-1: book 2, chapter 6');
    expect(place('De Legibus', 'lib. 7, c. 3')).toBe('de-legibus-2: book 7, chapter 3');
    expect(place('De Angelis', 'VIII, 12')).toBe('de-angelis: book 8, chapter 12');
    expect(place('', '', 'Suarez de Angel. l. VI. c. 17. n. 8. c. 20. n. 18')).toBe('de-angelis: book 6, chapter 17');
    expect(place('De Gratia', 'I, 8, 46')).toBe('de-gratia-1: book 1, chapter 8');
    expect(place('De Gratia', 'proleg. 4, c. 8')).toBe('de-gratia-prolegomena: prolegomenon 4, chapter 8');
    expect(place('De reprobatione', 'c. 8')).toBe('de-praedestinatione: book 5, chapter 8');
  });

  it('finds the Opus de religione\'s treatise, book and chapter, a treatise by its own title', () => {
    expect(place('de Religione', 'III, l. 1, c. 4, n. 10')).toBe('de-religione-1: treatise 3, book 1, chapter 4');
    expect(place('Commentarium in Summa Theol.', 't. 2, de Religione, tr. 7, lib. 2, chap. 6, n. 7'))
      .toBe('de-religione-3: treatise 7, book 2, chapter 6');
    expect(place('De Voto', 'lib. 4, c. 8')).toBe('de-religione-2: treatise 6, book 4, chapter 8');
  });

  it('is undefined for another author, a work not held, or a place not on its pages', () => {
    expect(place('De Legibus', 'II, c. 6', '', 'Vasquez')).toBeUndefined();
    expect(place('De justitia et jure', 'II, c. 6')).toBeUndefined();
    expect(place('De Legibus', 'lib. 9, c. 40')).toBeUndefined();
  });
});

describe('suarezWorkNamed', () => {
  it('names the work (its first volume) whether a place is read or not', () => {
    const named = (title: string) => suarezWorkNamed({ author: 'Suarez', title, location: '', raw: '' }, SUAREZ_WORKS);
    expect(named('Disputationes metaphysicae')).toBe('suarez-disputationes-metaphysicae-1');
    expect(named('Defensio fidei catholicae')).toBe('suarez-defensio-fidei');
    expect(named('De opere sex dierum')).toBe('suarez-de-opere-sex-dierum');
    expect(named('De Anima')).toBe('suarez-de-anima');
    expect(named('Opera omnia')).toBeUndefined();
  });
});

describe('the Suárez profile\'s full names', () => {
  it('names the authorities in full, not by an epithet or a numeral', async() => {
    const { fullNamer } = await import('./inline_citations.ts');
    const { ABBREVIATIONS } = await import('./suarez_excerpts.ts');
    const fullName = fullNamer(ABBREVIATIONS);
    expect(fullName('Scotus')).toBe('John Duns Scotus');
    expect(fullName('Vasquez')).toBe('Gabriel Vázquez');
    expect(fullName('Basil the Great')).toBe('Basil the Great');
    expect(fullName('Gregory the Great')).toBe('Gregory the Great');
    expect(fullName('Albert the Great')).toBe('Albert the Great');
    expect(fullName('Pope Alexander IV')).toBe('Pope Alexander IV');
    expect(fullName('Fifth Lateran Council')).toBe('Fifth Lateran Council');
    expect(fullName('Corpus Juris Canonici')).toBe('Corpus Juris Canonici');
  });
});
