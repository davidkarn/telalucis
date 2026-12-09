import { describe, expect, it } from '@jest/globals';
import { isSalmanticensesCitation, salmanticensesPlaces } from './salmanticenses_citations.ts';

const cite = (raw: string, author = 'Salmanticenses', title = '', location = '') => ({ author, title, location, raw });

const places = (raw: string, author?: string, title?: string) => salmanticensesPlaces(cite(raw, author, title))
  .map((g) => g.map((p) => `${ p.type } ${ p.value }`).join(', '));

describe('isSalmanticensesCitation', () => {
  it('takes the Cursus Theologicus by its disputation or its name', () => {
    expect(isSalmanticensesCitation(cite('Cf. Salmanticenses, tr. 22, disp. 8, dub. 1, n. 8'))).toBe(true);
    expect(isSalmanticensesCitation(cite('Salmant. Scholast. tr. 13. d. 10. n. 193'))).toBe(true);
    expect(isSalmanticensesCitation(cite('Carmelitani tractatu de Trinitate, disp. xv, dub. iv', 'Carmelites'))).toBe(true);
    expect(isSalmanticensesCitation(cite('Collegii Salmanticensis... Cursus Theologicus (Paris, 1878), V, 309.'))).toBe(true);
  });

  it('leaves the Moralis, the Complutenses\' philosophy, and books printed at Salamanca', () => {
    expect(isSalmanticensesCitation(cite('Salm. de Leg. d. c. 3. n. 64.', 'Salmanticenses', 'De Legibus'))).toBe(false);
    expect(isSalmanticensesCitation(cite('Salm. d. c. 6. n. 52.', 'Salmanticenses', 'Cursus Theologiae Moralis'))).toBe(false);
    expect(isSalmanticensesCitation(cite('Salm. de matr. c. 10. dub. 2. n. 42.'))).toBe(false);
    expect(isSalmanticensesCitation(cite('Carmelitani hic disp. XX, quæst. II', 'Carmelites'))).toBe(false);
    expect(isSalmanticensesCitation(cite('De Deo, Tr. III, disp. 9, dub. pp. 574, Salmant. 1611.', ''))).toBe(false);
  });
});

describe('salmanticensesPlaces', () => {
  it('reads the treatise (by its title first), disputation, dubium and paragraph', () => {
    expect(places('Salmanticenses, tr. 22, disp. 8, dub. 1, n. 8')).toEqual(['treatise 22, disputation 8, dubium 1, position 8']);
    expect(places('Salmant. Scholast. tr. 13. d. 10. n. 193')).toEqual(['treatise 13, disputation 10, position 193']);
    expect(places('(De Spe theol., disp. 1, dub. 3, n. 51)')).toEqual(['treatise 18, disputation 1, dubium 3, position 51']);
    expect(places('Carmelitani Salmanticenses tract. VI de Angelis, disp. X, dub. I')).toEqual(['treatise 7, disputation 10, dubium 1']);
    expect(places('Salmant. De Euch. sacr. disp. 4, dub. 5, n. 92')).toEqual(['treatise 23, disputation 4, dubium 5, position 92']);
  });

  it('reads only their part, up to the Moralis or another author', () => {
    expect(places('Cf. Salmanticenses, Tr. VIII, Disp. IV, Dub. IV, nn. 83 and 86; Gonet, "De Vitiis et Peccatis," Disp. IX'))
      .toEqual(['treatise 8, disputation 4, dubium 4, position 83']);
    expect(places('Sahm. Schol. tr. 13. D. 13. Dub. 1. et Mor. tr. 20. cap. 14. n. 8.'))
      .toEqual(['treatise 13, disputation 13, dubium 1']);
  });

  it('reads Palmé\'s tome and page', () => {
    expect(places('Salmanticenses, Cursus Theol. (Paris: 1870), VI, 450.')).toEqual(['volume 6, page 450']);
    expect(places('Cf. Salmanticenses, Cursus Theologicus (Paris, 1878), t. 12, p. 321.')).toEqual(['volume 12, page 321']);
  });
});
