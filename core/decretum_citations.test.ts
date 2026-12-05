import { describe, expect, it } from 'vitest';
import { decretumPlaces } from './decretum_citations.ts';

const place = (raw: string, location = '') => decretumPlaces({ raw, location }).map((g) => g.map((p) => `${ p.type[0] }${ p.value }`).join(' '));

describe('decretumPlaces', () => {
  it('reads distinctions, causes and questions, and canons by number', () => {
    expect(place('c. 4. Confirmandum. Dist. 50')).toEqual(['p1 d50 c4']);
    expect(place('c. Si quis, Dist. 57')).toEqual(['p1 d57']);
    expect(place('Can. 5. Caus. 23. q. 3')).toEqual(['p2 c23 q3 c5']);
    expect(place('Ex concil. Tiburicensi, et habetur, 27, quæst. 2, cap. Si quis')).toEqual(['p2 c27 q2']);
    expect(place('C. Ita diligere debet, c. 4. q. 3')).toEqual(['p2 c4 q3']);
    expect(place('C. Non debet (10.), dist. 3')).toEqual(['p1 d3 c10']);
    expect(place('Gregorius Papa in cap. Quædam lex xxxiii q. III')).toEqual(['p2 c33 q3']);
  });

  it('reads the treatises on penance and on consecration', () => {
    expect(place('Cf. de pœnit. Dist. V, cap. Falsas')).toEqual(['p2 c33 q3 d5']);
    expect(place('de Consecr. d. 5. c. 26')).toEqual(['p3 d5 c26']);
  });

  it('reads none from an ibid.', () => {
    expect(place('C. Qui admissa (14.), ibid.')).toEqual([]);
  });
});
