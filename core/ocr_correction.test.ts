import { describe, expect, it } from '@jest/globals';
import {
  correctedHtml, countWords, editDistance, emptyCounts, isVernacular, keptWords, ocrModel,
  type WordCounts,
} from './ocr_correction.ts';

// Counts of a text repeated
const counted = (text: string, times: number, counts: WordCounts = emptyCounts()): WordCounts => {
  for (let i = 0; i < times; i++) {
    countWords(counts, text);
  }
  return counts;
};

const reference = counted(
  'haec est quaestio nec videtur quod spiritus sanctus datur et hoc ex mss scilicet '
  + 'tamen haec dicit sed et haec ratio substantiae accipere et patet sed',
  100,
);
counted('es tu', 1, reference);
// a word used often, though far less than one a letter from it
counted('oblata est ei ab illo', 25, reference);
counted('est et ab', 2000, reference);
counted('lapsus manus', 50, reference);

// the OCR'd text: its abbreviations, read often, and a misread once
const corpus = counted('vat et edd codd cfr', 60);
counted('hoc es mss', 1, corpus);
counted('est vot', 1, corpus);

const model = ocrModel(reference, corpus);
const fixed = (html: string): string => correctedHtml(model, html).html;

describe('editDistance', () => {
  it('counts letters OCR confuses one edit, others two', () => {
    expect(editDistance('haer', 'haec')).toBe(1);
    expect(editDistance('es', 'ex')).toBe(1);
    expect(editDistance('nee', 'nec')).toBe(1);
    expect(editDistance('antem', 'autem')).toBe(1);
    expect(editDistance('donnum', 'donum')).toBe(1);
    expect(editDistance('substantie', 'substantiae')).toBe(1);
    expect(editDistance('lapsurus', 'lapsus')).toBe(2);
  });
});

describe('correctedHtml', () => {
  it('corrects words that are none to frequent ones near them', () => {
    expect(fixed('<p>Unde nee videtur, quod <i>spiritns</i> sanctus datur.</p>'))
      .toBe('<p>Unde nec videtur, quod <i>spiritus</i> sanctus datur.</p>');
    expect(fixed('<p>et haer ratio</p>')).toBe('<p>et haec ratio</p>');
  });

  it('lists what it changed, as written', () => {
    expect(correctedHtml(model, 'Nee videtur').changes).toEqual([{ from: 'Nee', to: 'Nec' }]);
  });

  it('keeps words of the OCR\'d texts read often (abbreviations)', () => {
    expect(fixed('Vat. et edd. 4, 5; codd. cfr.')).toBe('Vat. et edd. 4, 5; codd. cfr.');
  });

  it('corrects a word to a far more frequent one only when the words both sides favour it', () => {
    expect(fixed('hoc es mss')).toBe('hoc ex mss');
    expect(fixed('es tu')).toBe('es tu');
  });

  it('keeps a word the reference has often, though the words beside it favour another', () => {
    expect(fixed('est ei ab')).toBe('est ei ab');
  });

  it('keeps a variant reading near the reading it is to', () => {
    expect(fixed('legunt haer pro haec')).toBe('legunt haer pro haec');
  });

  it('keeps words in capitals, touching digits, and abbreviations', () => {
    expect(fixed('cod. NEE et')).toBe('cod. NEE et');
    expect(fixed('nee2 et')).toBe('nee2 et');
    expect(fixed('quod ha- nee')).toBe('quod ha- nee');
    expect(fixed('quod ha-<br/>nee')).toBe('quod ha-<br/>nee');
    expect(fixed('haec dici sed')).toBe('haec dicit sed');
    expect(fixed('haec dici. sed')).toBe('haec dici. sed');
  });

  it('keeps a word two edits away without words beside it going with the correction', () => {
    expect(fixed('quia lapsurus erat')).toBe('quia lapsurus erat');
  });

  it('leaves tags and entities alone', () => {
    expect(fixed('<sup>1</sup> nee&amp;<br/>videtur')).toBe('<sup>1</sup> nec&amp;<br/>videtur');
  });

  it('keeps a capitalized word (a name) unless the words beside it favour the correction', () => {
    expect(fixed('dixit Vot hic')).toBe('dixit Vot hic');
    expect(fixed('cum Vot et')).toBe('cum Vat et');
  });
});

describe('correctedHtml with a dictionary\'s forms', () => {
  const withForms = ocrModel(reference, corpus, {
    words: new Set(['lapsurus', 'paret']), names: new Set(['sixto', 'iesu']),
  });
  const counts    = counted('in nomine iesu', 50, emptyCounts());
  const named     = ocrModel(counts, emptyCounts(), { words: new Set(), names: new Set(['iesu']) });

  it('keeps a word the dictionary has, though neither text has it', () => {
    expect(correctedHtml(withForms, 'ut paret ad').html).toBe('ut paret ad');
    expect(correctedHtml(model, 'ut paret ad').html).toBe('ut patet ad');
  });

  it('keeps a name the dictionary has only capitalized', () => {
    expect(correctedHtml(withForms, 'cum Sixto et').changes).toEqual([]);
  });

  it('capitalizes the "I" of a name read as "l"', () => {
    expect(correctedHtml(named, 'in nomine lesu').html).toBe('in nomine Iesu');
  });
});

describe('isVernacular', () => {
  it('tells an Italian or French page from a Latin one', () => {
    expect(isVernacular('Che cosa è la Dottrina cristiana? È quella che ci insegna la strada del '
      + 'Paradiso, e la volontà di Dio nella vita.')).toBe(true);
    expect(isVernacular('Les sacrements sont des signes de la grâce, pour la vie dans cette Église.'))
      .toBe(true);
    expect(isVernacular('Quaeritur an libri sacri sint verbum Dei; et dicimus quod sunt, quia Deus '
      + 'est auctor eorum, ut docet Ecclesia in concilio Tridentino.')).toBe(false);
  });
});

describe('keptWords', () => {
  it('keeps forms, short Latin words and medieval spellings of common words, not misreads', () => {
    const texts = emptyCounts();
    countWords(texts, `${ 'haec '.repeat(25) }hec precessit ${ 'praecessit '.repeat(25) }el it robis`);
    const kept  = keptWords({ words: new Set(['praecessit', 'haec', 'nobis', 'robis', 'vittae']), names: new Set() }, texts);
    expect(['hec', 'precessit', 'uittae', 'en'].every((w) => kept.has(w))).toBe(true);
    expect(['el', 'it', 'robis'].some((w) => kept.has(w))).toBe(false);
  });
});
