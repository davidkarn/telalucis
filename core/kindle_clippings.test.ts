import { describe, expect, it } from '@jest/globals';
import {
  addedAtOf, locateQuote, mergeClippings, parseClippings, planSync, textWords, titleAndAuthorOf,
  titleForms, type Clipping, type StoredClipping,
} from './kindle_clippings.ts';

const entry = (title: string, meta: string, text: string) => `${ title }\r\n- ${ meta }\r\n\r\n${ text }\r\n==========\r\n`;

const FILE = '\uFEFF'
  + entry('Little Office (Taunton, Ethelred L. (Ethelred Luke), 1857-1907)',
          'Your Highlight on page 20 | Location 206-211 | Added on Sunday, December 6, 2026 10:18:35 PM',
          'Prayer is the lifting up of the heart.')
  + entry('Little Office (Taunton, Ethelred L. (Ethelred Luke), 1857-1907)',
          'Your Note on page 21 | Location 211 | Added on Sunday, December 6, 2026 10:19:19 PM',
          'What it means to pray')
  + entry('\uFEFFLeviathan (Francis, Samuel)',
          'Your Bookmark on Location 9 | Added on Monday, August 4, 2025 1:02:03 AM', '')
  + entry('Leviathan (Francis, Samuel)',
          'Your Highlight on Location 100-102 | Added on Monday, August 4, 2025 1:02:03 AM',
          'The elite   rules.')
  + entry('Leviathan (Francis, Samuel)',
          'Your Highlight on Location 99-104 | Added on Monday, August 4, 2025 1:05:00 AM',
          'Always, the elite rules.');

describe('parseClippings', () => {
  it('reads each entry: its book, kind, page, locations, when and text', () => {
    const { entries, unread } = parseClippings(FILE);

    expect(unread).toBe(0);
    expect(entries).toHaveLength(5);
    expect(entries[0]).toEqual({
      title:         'Little Office',
      author:        'Taunton, Ethelred L. (Ethelred Luke), 1857-1907',
      kind:          'highlight',
      page:          '20',
      locationStart: 206,
      locationEnd:   211,
      addedAt:       '2026-12-06T22:18:35.000Z',
      text:          'Prayer is the lifting up of the heart.',
    });
    expect(entries[1]).toMatchObject({ kind: 'note', locationStart: 211, locationEnd: 211 });
    expect(entries[2]).toMatchObject({ title: 'Leviathan', kind: 'bookmark', page: null });
  });

  it('counts what it can\'t read', () => {
    expect(parseClippings('Book (A)\n- Votre surlignement\n\ntext\n==========\n').unread).toBe(1);
  });
});

describe('addedAtOf and titleAndAuthorOf', () => {
  it('reads a Kindle\'s dates', () => {
    expect(addedAtOf('Friday, April 5, 2019 12:04:32 AM')).toBe('2019-04-05T00:04:32.000Z');
    expect(addedAtOf('Friday, April 5, 2019 12:04:32 PM')).toBe('2019-04-05T12:04:32.000Z');
    expect(addedAtOf('sometime')).toBeNull();
  });

  it('takes the last brackets for the author', () => {
    expect(titleAndAuthorOf('Paradise Lost (Penguin Classics) (Milton, John)'))
      .toEqual({ title: 'Paradise Lost (Penguin Classics)', author: 'Milton, John' });
    expect(titleAndAuthorOf('No author')).toEqual({ title: 'No author', author: '' });
  });
});

describe('mergeClippings', () => {
  const clippings = mergeClippings(parseClippings(FILE).entries);

  it('puts a note with its highlight, and leaves bookmarks out', () => {
    expect(clippings).toHaveLength(2);
    expect(clippings[0]).toMatchObject({
      title: 'Little Office', quote: 'Prayer is the lifting up of the heart.', body: 'What it means to pray',
    });
  });

  it('keeps the latest of overlapping highlights, with the first one\'s key', () => {
    expect(clippings[1]).toMatchObject({
      quote:         'Always, the elite rules.',
      locationStart: 99,
      locationEnd:   104,
      key:           'Leviathan\u001FFrancis, Samuel\u001FHL100',
    });
  });

  it('keeps a note on no highlight on its own', () => {
    const lone = mergeClippings(parseClippings(entry('B (A)', 'Your Note on Location 5 | Added on Monday, August 4, 2025 1:02:03 AM', 'Hm')).entries);
    expect(lone).toEqual([expect.objectContaining({ quote: '', body: 'Hm', key: 'B\u001FA\u001FNL5' })]);
  });
});

describe('planSync', () => {
  const clip   = (over: Partial<Clipping>): Clipping => ({
    key:           'B\u001FA\u001FHL10',
    title:         'B',
    author:        'A',
    page:          null,
    locationStart: 10,
    locationEnd:   12,
    addedAt:       null,
    quote:         'q',
    body:          '',
    ...over,
  });
  const stored = (over: Partial<StoredClipping>): StoredClipping => ({
    key:           'B\u001FA\u001FHL10',
    title:         'B',
    author:        'A',
    page:          null,
    locationStart: 10,
    locationEnd:   12,
    quote:         'q',
    body:          '',
    id:            '1',
    noteId:        '7',
    ...over,
  });


  it('makes the new, leaves the same alone, and changes the changed', () => {
    expect(planSync([], [clip({})])).toEqual([{ create: clip({}) }]);
    expect(planSync([stored({})], [clip({})])).toEqual([{ unchanged: clip({}), id: '1', noteId: '7' }]);
    expect(planSync([stored({})], [clip({ body: 'mine' })])).toEqual([{
      update: clip({ body: 'mine' }), id: '1', noteId: '7', quoteChanged: false, bodyChanged: true,
    }]);
  });

  it('finds a highlight made longer by its location', () => {
    const longer = clip({ key: 'B\u001FA\u001FHL8', locationStart: 8, quote: 'more q' });
    expect(planSync([stored({})], [longer])).toEqual([{
      update: longer, id: '1', noteId: '7', quoteChanged: true, bodyChanged: false,
    }]);
  });

  it('doesn\'t make again one whose note was deleted', () => {
    expect(planSync([stored({ noteId: null })], [clip({})])).toEqual([{ deleted: clip({}), id: '1' }]);
  });
});

describe('titleForms and textWords', () => {
  it('compares titles by their words, and their main title', () => {
    expect(titleForms('The-Little-Office-of-Our-Lady')).toEqual(['the little office of our lady']);
    expect(titleForms('On the Mystagogy (Popular Patristics Series Book 59): A Study'))
      .toEqual(['on the mystagogy a study', 'on the mystagogy']);
  });

  it('makes broken words whole and leaves numbers and accents out', () => {
    expect(textWords('Creator,139 specu- lative Ecclésia [^12] God’s'))
      .toEqual(['creator', 'speculative', 'ecclesia', 'god', 's']);
  });
});

describe('locateQuote', () => {
  const pages = [
    { pageNumber: 17, text: 'We cannot get a better definition. Prayer is the lifting up' },
    { pageNumber: 18, text: 'of the heart and mind to God. It is, in its simplest form, an act' },
  ];

  it('finds a quote word for word, on the page it starts', () => {
    expect(locateQuote('Prayer is the lifting up of the heart and mind', pages)).toEqual({ pageNumber: 17, score: 1 });
    expect(locateQuote('heart and mind to God', pages)).toEqual({ pageNumber: 18, score: 1 });
  });

  it('finds one with words read differently, and scores it by how much agrees', () => {
    const found = locateQuote('Prayer is the liftinq up of the heart and mind to God', pages);
    expect(found?.pageNumber).toBe(17);
    expect(found!.score).toBeGreaterThan(0.5);
    expect(found!.score).toBeLessThan(1);
  });

  it('finds nothing of a quote not there', () => {
    expect(locateQuote('Something else entirely written here', pages)).toBeUndefined();
  });
});
