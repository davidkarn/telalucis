import { describe, expect, it } from '@jest/globals';
import { issueCopies, issueName, issuePeriods, issueTitle, periodOf } from './journal_issues.ts';

describe('issueName', () => {
  it('reads the date, volume and number from an archive.org identifier', () => {
    expect(issueName('sim_american-catholic-philosophical-quarterly_1951-07_25_3'))
      .toEqual({ date: '1951-07', volume: '25', part: '3' });
    expect(issueName('sim_american-catholic-philosophical-quarterly_the-new-scholasticism_1931_5_contents'))
      .toEqual({ date: '1931', volume: '5', part: 'contents' });
    expect(issueName('res-philosophica_november-1958-may-1959_36'))
      .toEqual({ date: 'november 1958-may 1959', volume: '36', part: null });
  });

  it('passes over the "_0" of a second scan, and names without a date', () => {
    expect(issueName('res-philosophica_1949-11_27_1_0')).toEqual({ date: '1949-11', volume: '27', part: '1' });
    expect(issueName('franciscanstudie0013unse')).toEqual({ date: null, volume: null, part: null });
  });
});

describe('periodOf', () => {
  it('reads months, ranges of months, and years', () => {
    expect(periodOf('1951-07')).toEqual({ start: '1951-07-01', end: '1951-07-31', precision: 'month' });
    expect(periodOf('february-march 1926')).toEqual({ start: '1926-02-01', end: '1926-03-31', precision: 'range' });
    expect(periodOf('november 1958-may 1959')).toEqual({ start: '1958-11-01', end: '1959-05-31', precision: 'range' });
    expect(periodOf('1939-1986')).toEqual({ start: '1939-01-01', end: '1986-12-31', precision: 'range' });
    expect(periodOf('Franciscan Studies 1953: Vol 13')).toEqual({ start: '1953-01-01', end: '1953-12-31', precision: 'year' });
    expect(periodOf('Vol 13')).toBeNull();
    expect(periodOf('1902-08-01')).toEqual({ start: '1902-08-01', end: '1902-08-31', precision: 'month' });
  });

  it('reads quarters and seasons, a winter running from its December into the next year', () => {
    expect(periodOf('first-quarter 1950')).toEqual({ start: '1950-01-01', end: '1950-03-31', precision: 'range' });
    expect(periodOf('last-quarter 1948')).toEqual({ start: '1948-10-01', end: '1948-12-31', precision: 'range' });
    expect(periodOf('spring 1947')).toEqual({ start: '1947-03-01', end: '1947-05-31', precision: 'range' });
    expect(periodOf('autumn 1958')).toEqual({ start: '1958-09-01', end: '1958-11-30', precision: 'range' });
    expect(periodOf('winter 1959 1960')).toEqual({ start: '1959-12-01', end: '1960-02-29', precision: 'range' });
    expect(periodOf('winter 1949')).toEqual({ start: '1949-12-01', end: '1950-02-28', precision: 'range' });
  });
});

describe('issuePeriods', () => {
  it('runs a month\'s issue until the next, the last for as long as issues usually are apart', () => {
    const periods = issuePeriods(['1951-01', '1951-04', '1951-07', '1951', '1951-10'].map(periodOf));
    expect(periods.map((p) => `${ p!.start } ${ p!.end }`)).toEqual([
      '1951-01-01 1951-03-31',
      '1951-04-01 1951-06-30',
      '1951-07-01 1951-09-30',
      '1951-01-01 1951-12-31',
      '1951-10-01 1951-12-31',
    ]);
  });

  it('ends an issue with no other in the six months after it with its usual span', () => {
    const periods = issuePeriods(['1940-01', '1940-04', '1942-01'].map(periodOf));
    expect(periods.map((p) => p!.end)).toEqual(['1940-03-31', '1940-06-30', '1942-03-31']);
  });
});

describe('issueTitle', () => {
  it('prefers archive.org\'s title, else makes one from the name', () => {
    expect(issueTitle('The Thomist', issueName('x_1947_10_contents'), null))
      .toBe('The Thomist 1947: Vol 10 Table of Contents');
    expect(issueTitle('The Thomist', issueName('x_1948-01_11_1'), ' The Thomist 1948-01: Vol 11 Iss 1 '))
      .toBe('The Thomist 1948-01: Vol 11 Iss 1');
  });
});

describe('issueCopies', () => {
  const plain = 'sim_american-ecclesiastical-review_1902-08_27_2';
  const named = 'sim_american-ecclesiastical-review_the-ecclesiastical-review_1902-08-01_27_2';
  const other = 'sim_american-ecclesiastical-review_1902-09_27_3';

  it('keeps the copy named by the journal alone', () => {
    expect(issueCopies([named, plain, other])).toEqual([{ name: named, copyOf: plain }]);
  });

  it('keeps the copy ranked lowest first', () => {
    expect(issueCopies([named, plain], (n) => (n === named ? 0 : 1))).toEqual([{ name: plain, copyOf: named }]);
  });

  it('passes over a second scan marked "_0", and leaves names without a date or volume alone', () => {
    expect(issueCopies(['res-philosophica_1949-11_27_1', 'res-philosophica_1949-11_27_1_0', 'franciscanstudie0013unse', 'franciscanstudie0014unse']))
      .toEqual([{ name: 'res-philosophica_1949-11_27_1_0', copyOf: 'res-philosophica_1949-11_27_1' }]);
  });

  it('tells apart parts of the same volume and month', () => {
    expect(issueCopies(['x_1931_5_contents', 'x_1931_5_index'])).toEqual([]);
  });
});
