import { describe, expect, it } from '@jest/globals';
import { latinFilePath, latinRows } from './aquinas_latin.ts';

describe('latinRows', () => {
  it('pairs the Latin cell with the English, leaving out Greek and contents rows', () => {
    const rows = latinRows(`<html><head><title>x</title></head><body><table>
      <tr><td><a href="#1">Articulus 1</a></td><td><a href="#1">Article 1</a></td></tr>
      <tr><td><p>Ad primum ergo dicendum, quod non est in rebus</p><p>Et ideo sic.</p></td>
          <td><p>1. To the first, then, it must be said that it is not in things.</p></td></tr>
      <tr><td>Ἀρχὴ τῆς σοφίας</td><td>The beginning of wisdom</td></tr>
      <tr><td>τὸ τί ἦν εἶναι</td><td>Quod quid erat esse et sicut est in definitione</td><td>The what-it-was-to-be, as in the definition</td></tr>
    </table></body></html>`);

    expect(rows).toEqual([
      { paragraphs: ['Ad primum ergo dicendum, quod non est in rebus', 'Et ideo sic.'],
        primaryText: '1. To the first, then, it must be said that it is not in things.' },
      { paragraphs: ['Quod quid erat esse et sicut est in definitione'],
        primaryText: 'The what-it-was-to-be, as in the definition' },
    ]);
  });
});

describe('latinFilePath', () => {
  it('is the file itself when two-column, else its namesake in the root', () => {
    expect(latinFilePath({ path: 'SSMatthew.htm', bilingual: true })).toBe('SSMatthew.htm');
    expect(latinFilePath({ path: 'english/Physics3.htm' })).toBe('Physics3.htm');
  });
});
