import { describe, expect, it } from '@jest/globals';
import type { ChatPassage } from './chats.ts';
import {
  nameWords, searchingDescription, toolResult, toolSearch, type ToolSearch,
} from './chat_tools.ts';

const passage = (n: number): ChatPassage => ({
  n, passageId: String(n * 10), bookId: 'b', title: 'Breviloquium', author: 'Bonaventure',
  pageNumber: n, endPageNumber: n, printedPageNumber: String(n), text: `text ${ n }`,
});

describe('toolSearch', () => {
  it('reads the query, mode and limits, trimmed', () => {
    expect(toolSearch('{"query":" illumination ","mode":"meaning","author":"Bonaventure","title":""}'))
      .toEqual({ query: 'illumination', mode: 'meaning', author: 'Bonaventure' });
  });

  it('searches both ways when the mode is missing or unknown', () => {
    expect(toolSearch('{"query":"grace","mode":"fast"}')).toEqual({ query: 'grace', mode: 'both' });
  });

  it('says what is wrong with arguments it cannot use', () => {
    expect(toolSearch('{"author":"Scotus"}')).toEqual({ error: 'Give a query to search for.' });
    expect(toolSearch('{"query":')).toEqual({ error: 'The arguments weren\'t JSON.' });
    expect(toolSearch('')).toEqual({ error: 'Give a query to search for.' });
  });
});

describe('nameWords', () => {
  it('leaves out titles and particles', () => {
    expect(nameWords('St. Bonaventure')).toEqual(['bonaventure']);
    expect(nameWords('Pope Leo XIII')).toEqual(['leo', 'xiii']);
    expect(nameWords('Duns Scotus, John')).toEqual(['duns', 'scotus', 'john']);
  });
});

describe('searchingDescription', () => {
  it('says what is searched for and in what', () => {
    expect(searchingDescription({ query: 'univocity', mode: 'both', author: 'Scotus', category: 'Latin' }))
      .toBe('Searching for “univocity” by Scotus in Latin');
  });
});

describe('toolResult', () => {
  const search: ToolSearch = { query: 'illumination', mode: 'both', author: 'Bonaventure' };
  const limits             = { authors: ['Bonaventure, Saint'], categories: [], bookCount: 2 };

  it('gives the new passages, and names those given before by number', () => {
    const result = toolResult(search, limits, [passage(4), passage(9)], new Set([4]));

    expect(result).toContain('authors matched: Bonaventure, Saint. 2 books searched');
    expect(result).toContain('<passage number="9">');
    expect(result).not.toContain('<passage number="4">');
    expect(result).toContain('Also found, given before: 4.');
  });

  it('says when nothing matched the limits, or nothing was found', () => {
    expect(toolResult(search, { ...limits, authors: [], bookCount: 0 }, [], new Set()))
      .toContain('authors matched: none. 0 books searched.)\n\nNo books in the collection matched');
    expect(toolResult({ query: 'x', mode: 'both' }, null, [], new Set())).toBe('No passages were found: try other words.');
  });
});
