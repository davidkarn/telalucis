import { describe, expect, it } from '@jest/globals';
import { relinkPlan, type RelinkCitation, type WorkPages } from './citation_relinking.ts';
import { AQUINAS_AUTHOR } from './citation_authors.ts';

let nextId = 1;
const cite = (source: string, author: string, title: string, raw: string, extra: Partial<RelinkCitation> = {}): RelinkCitation => ({
  id:                String(nextId++),
  source_book_id:    source,
  author,
  title,
  location:          '',
  raw,
  reference_book_id: null,
  ...extra,
});

const BOOKS = [
  { id: 'summa-theologiae', title: 'Summa Theologiae', author: 'Thomas Aquinas' },
  { id: 'npnf102-city-of-god', title: 'The City of God', author: 'Augustine of Hippo' },
  { id: 'denzinger', title: 'Enchiridion symbolorum et definitionum', author: 'Denzinger, Heinrich, 1819-1883' },
  { id: 'cg', title: 'Summa Contra Gentiles', author: 'Thomas Aquinas' },
];

// the City of God's pages: book 14, chapters 1 to 3
const PAGES: WorkPages = new Map([
  ['npnf102-city-of-god', [1, 2, 3].map((n) => ({ pageId: n, parts: [{ type: 'book', value: 14 }, { type: 'chapter', value: n }] }))],
]);

describe('relinkPlan', () => {
  it('points citations of the Summa at it with their places, an "Ibid." from the one before', () => {
    const plan = relinkPlan([
      cite('a', 'St. Thomas', 'Summa Theologica', 'Summa Theol., I, q. 2, a. 3.', { reference_book_id: 'summa-theologiae' }),
      cite('a', 'St. Thomas', 'Summa Theologica', 'Ibid., a. 4.'),
    ], BOOKS, PAGES);

    expect(plan.located).toEqual([{
      bookId:    'summa-theologiae',
      citations: [{ id: expect.any(String), groups: [{ raw: 'Ibid., a. 4.', parts: expect.arrayContaining([{ type: 'question', value: 2 }]) }] }],
    }]);
    expect(plan.links).toEqual([]);
  });

  it('leaves out a Summa place that is no question of it', () => {
    const pages: WorkPages = new Map([...PAGES, ['summa-theologiae', [{ pageId: 1,
                                                                        parts:  [
                                                                          { type: 'book', value: 1 }, { type: 'question', value: 2 }, { type: 'article', value: 3 },
                                                                        ] }]]]);
    const plan             = relinkPlan([
      cite('a', 'St. Thomas', 'Summa Theologica', 'Summa Theol., I, q. 2.'),
      cite('a', 'St. Thomas', 'Summa Theologica', 'Summa Theol., I, q. 267.'),
    ], BOOKS, pages);
    expect(plan.located[0]!.citations.map((c) => c.groups[0]!.parts)).toEqual([
      [{ type: 'book', value: 1 }, { type: 'question', value: 2 }],
    ]);
    expect(plan.unplaced).toBe(1);
  });

  it('reads a Summa citation\'s place from its location when its raw text has none', () => {
    const plan = relinkPlan([
      cite('a', 'St. Thomas', 'Summa Theologica', 'Manifestum est quod homo non est anima tantum.', { location: '1, q. 75, a. 4' }),
    ], BOOKS, PAGES);
    expect(plan.located[0]!.citations[0]!.groups[0]!.parts).toEqual([
      { type: 'book', value: 1 }, { type: 'question', value: 75 }, { type: 'article', value: 4 },
    ]);
  });

  it('reads an alias work\'s places on its pages, leaving those on no page unlinked', () => {
    const plan = relinkPlan([
      cite('a', 'Augustine', 'De Civ. Dei', 'De Civ. Dei, xiv, 2', { location: 'xiv, 2' }),
      cite('a', 'Augustine', 'De Civ. Dei', 'De Civ. Dei, xxii, 9', { location: 'xxii, 9' }),
    ], BOOKS, PAGES);

    expect(plan.located.map((l) => [l.bookId, l.citations.map((c) => c.groups.map((g) => g.parts))])).toEqual([
      ['npnf102-city-of-god', [[[{ type: 'book', value: 14 }, { type: 'chapter', value: 2 }]]]],
    ]);
    expect(plan.unplaced).toBe(1);
  });

  it('matches the others by author and title, never to their own book', () => {
    const plan = relinkPlan([
      cite('a', 'Denzinger', 'Enchiridion Symbolorum', 'Denzinger, Enchiridion Symbolorum, n. 3'),
      cite('denzinger', 'Denzinger', 'Enchiridion Symbolorum', 'Enchiridion, n. 4'),
      cite('a', 'Denzinger', 'Enchiridion Symbolorum', 'Denz., n. 5', { reference_book_id: 'other' }),
    ], BOOKS, PAGES);

    expect(plan.links.map((l) => l.bookId)).toEqual(['denzinger']);
  });

  it('fills in the authors the extraction left out, and then links them', () => {
    const plan = relinkPlan([cite('a', '', 'Summa Contra Gentiles', 'Summa Contra Gentiles, III, 69')], BOOKS, PAGES);

    expect(plan.names).toEqual([{ id: expect.any(String), author: AQUINAS_AUTHOR, title: 'Summa Contra Gentiles' }]);
    expect(plan.links.map((l) => l.bookId)).toEqual(['cg']);
  });

  it('links only to the books given', () => {
    const plan = relinkPlan([cite('a', 'Denzinger', 'Enchiridion Symbolorum', 'Denz.')], [BOOKS[1]!], PAGES);
    expect(plan.links).toEqual([]);
  });
});

describe('relinkPlan, citations of the Bible', () => {
  const books            = [...BOOKS, { id: 'douay-rheims', title: 'The Holy Bible: Douay-Rheims', author: 'Bible' }];
  const pages: WorkPages = new Map([...PAGES, ['douay-rheims', [
    { pageId: 1, parts: [{ type: 'book', value: 47 }, { type: 'chapter', value: 5 }] },
  ]]]);

  it('points them at the Bible held, by its alternate id, with Douay places', () => {
    const placed   = cite('a', 'Bible', 'Matthew', 'Matth. 5, 48', { location: '5, 48' });
    const unplaced = cite('a', 'Bible', 'Psalms', 'Ps. 32, 6', { location: '32, 6' });
    const plan     = relinkPlan([placed, unplaced], books, pages);

    expect(plan.located).toEqual([{ bookId:    'bible',
                                    citations: [{ id:     placed.id,
                                                  groups: [{ raw:   '5, 48',
                                                             parts: [
                                                               { type: 'book', value: 47 }, { type: 'chapter', value: 5 }, { type: 'verse', value: 48 },
                                                             ] }] }] }]);
    expect(plan.links).toEqual([{ citationId: unplaced.id, bookId: 'bible' }]);
  });

  it('leaves them when no Bible is held', () => {
    const plan = relinkPlan([cite('a', 'Bible', 'Matthew', 'Matth. 5, 48', { location: '5, 48' })], BOOKS, pages);
    expect(plan.located).toEqual([]);
    expect(plan.links).toEqual([]);
  });
});

describe('relinkPlan, citations of the Sentences', () => {
  it('reads their places, in a commentary from the distinction it comments on', () => {
    const pages: WorkPages = new Map([['bonaventure-in-i-sententiarum', [{ pageId: 26,
                                                                           parts:  [
                                                                             { type: 'book', value: 1 }, { type: 'distinction', value: 1 }, { type: 'article', value: 1 },
                                                                           ] }]]]);
    const books            = [...BOOKS, { id: 'bonaventure-in-i-sententiarum', title: 'In Primum Librum Sententiarum', author: 'Bonaventure' }];
    const c                = cite('bonaventure-in-i-sententiarum', 'Magistri', '', 'Vide hic lit. Magistri, c. 2.', {
      location: 'c. 2', source_footnote_page: 26,
    });
    const plan             = relinkPlan([c], books, pages);

    expect(plan.names).toEqual([{ id: c.id, author: 'Peter Lombard', title: 'Sentences' }]);
    expect(plan.regrouped).toEqual([{ id:     c.id,
                                      groups: [{ raw:   'c. 2',
                                                 parts: [
                                                   { type: 'book', value: 1 }, { type: 'distinction', value: 1 }, { type: 'chapter', value: 2 },
                                                 ] }] }]);
    expect(plan.links).toEqual([]);
  });
});

describe('relinkPlan, citations of Aquinas\'s commentary on the Sentences', () => {
  const books = [...BOOKS, { id: 'aquinas-commentary-on-the-sentences', title: 'Commentary on the Sentences', author: 'Thomas Aquinas' }];

  it('points them at it with their places, those it has no page of too', () => {
    const placed = cite('a', 'St. Thomas', 'In I Sent.', 'In I Sent., d. 3, q. 2, a. 3 ad 3.', { location: 'd. 3, q. 2, a. 3 ad 3' });
    const before = cite('a', 'St. Thomas', 'Commentary on the Sentences', '2 d. 26 q. 1 a 5', {
      location: '2 d. 26 q. 1 a 5', reference_book_id: 'aquinas-commentary-on-the-sentences',
    });
    const bare   = cite('a', 'St. Thomas', 'In III Sent.', 'Op. cit., p. 389.', { location: 'p. 389' });
    const plan   = relinkPlan([placed, before, bare], books, PAGES);

    expect(plan.located).toEqual([{ bookId:    'aquinas-commentary-on-the-sentences',
                                    citations: [
                                      { id:     placed.id,
                                        groups: [{ raw:   'd. 3, q. 2, a. 3 ad 3',
                                                   parts: [
                                                     { type: 'book', value: 1 }, { type: 'distinction', value: 3 }, { type: 'question', value: 2 }, { type: 'article', value: 3 },
                                                   ] }] },
                                      { id:     before.id,
                                        groups: [{ raw:   '2 d. 26 q. 1 a 5',
                                                   parts: [
                                                     { type: 'book', value: 2 }, { type: 'distinction', value: 26 }, { type: 'question', value: 1 }, { type: 'article', value: 5 },
                                                   ] }] },
                                    ] }]);
    expect(plan.links).toEqual([{ citationId: bare.id, bookId: 'aquinas-commentary-on-the-sentences' }]);
  });
});
