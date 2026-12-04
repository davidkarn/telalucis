import { describe, expect, it } from 'vitest';
import { citationExcerpts } from './inline_citations.ts';
import { POINSOT_PROFILE } from './poinsot_excerpts.ts';

const page = (...htmls: string[]) => [{
  pageNumber: 7,
  blocks:     htmls.map((html) => ({ bbox: [0, 0, 1, 1] as [number, number, number, number], label: 'Text' as const, html, citations: [] })),
}];

describe('POINSOT_PROFILE', () => {
  it('finds an author\'s places, not his own references or names alone', () => {
    const got = citationExcerpts(page(
      '<p>Alii, ut Vasquez II tomo primæ partis, disp. CLXXXI, capite primo.</p>',
      '<p>Et hoc est quod diximus supra disp. 5, art. 2, et infra q. 4.</p>',
      '<p>Ut ipse Vasquez dicit, non potest dari.</p>',
      '<p>Docet D. Thomas in 1 p., q. 25, art. 2.</p>',
    ), POINSOT_PROFILE);

    expect(got.map((e) => e.position)).toEqual([0, 3]);
  });
});
