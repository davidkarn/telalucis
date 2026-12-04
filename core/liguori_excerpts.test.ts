import { describe, expect, it } from 'vitest';
import { excerptCitations, excerptRequests, type Excerpt } from './inline_citations.ts';
import { citationExcerpts, fullName } from './liguori_excerpts.ts';

const page = (pageNumber: number, ...htmls: string[]) => ({
  pageNumber,
  blocks: htmls.map((html) => ({ bbox: [0, 0, 1, 1] as [number, number, number, number], label: 'Text' as const, html, citations: [] })),
});

describe('citationExcerpts', () => {
  it('finds italic citations with a place, and abbreviated names before one', () => {
    const got = citationExcerpts([page(3,
      '<p>Quod docent <i>Less. lib. 2 c. 11 d. 21. Bon. d. 1 q. 3 p. 2.</i> Sed contrà.</p>',
      '<p>Ità Sanchez 2. mor. c. 12. Suar. etc.</p>',
      '<p>Nulla hic auctoritas <i>Fides</i> citatur.</p>',
    )]);

    expect(got.map((e) => [e.id, e.position])).toEqual([['3.0.0', 0], ['3.1.0', 1]]);
    expect(got[0]!.text).toContain('_Less. lib. 2 c. 11 d. 21. Bon. d. 1 q. 3 p. 2._');
    expect(got[1]!.text).toContain('Sanchez 2. mor. c. 12');
  });

  it('joins citations near each other into one excerpt', () => {
    const got = citationExcerpts([page(1, '<p><i>Laym. l. 1 n. 2.</i> et <i>Salm. c. 3 n. 4.</i></p>')]);
    expect(got).toHaveLength(1);
  });
});

describe('excerptRequests', () => {
  it('keeps at most MAX_EXCERPTS in a request, in order', () => {
    const excerpts: Excerpt[] = Array.from({ length: 85 }, (_, i) => ({
      id: String(i), pageNumber: 1, position: i, text: 'x',
    }));
    expect(excerptRequests(excerpts).map((r) => r.length)).toEqual([40, 40, 5]);
  });
});

describe('excerptCitations', () => {
  it('places each citation in its excerpt\'s block, and drops unknown ids', () => {
    const excerpts: Excerpt[] = [{ id: '3.1.0', pageNumber: 3, position: 1, text: '_Laym. l. 1 n. 2._' }];
    const citation = {
      author: 'Paul Laymann', title: 'Theologia Moralis', collection: null, issue: null, location: 'l. 1 n. 2',
      raw: 'Laym. l. 1 n. 2.', locationsCited: [],
    };
    const got = excerptCitations('liguori-theologia-moralis', excerpts, {
      excerpts: [{ id: '3.1.0', citations: [citation] }, { id: '9.9.9', citations: [citation] }],
    }, fullName);

    expect(got).toHaveLength(1);
    expect(got[0]).toMatchObject({
      pageNumber: 3, position: 1,
      citation:   { author: 'Paul Laymann', source: { bookId: 'liguori-theologia-moralis', footnotePage: 3 } },
    });
  });
});

describe('fullName', () => {
  it('gives an authority\'s name in full however it\'s cited', () => {
    expect(fullName('Sanchez')).toBe('Tomás Sánchez');
    expect(fullName('Tomás Sánchez')).toBe('Tomás Sánchez');
    expect(fullName('Palao')).toBe('Ferdinand de Castro Palao');
    expect(fullName('Laymann')).toBe('Paul Laymann');
    expect(fullName('Navarrus')).toBe('Martín de Azpilcueta');
    expect(fullName('Tapia')).toBe('Tapia');
  });
});
