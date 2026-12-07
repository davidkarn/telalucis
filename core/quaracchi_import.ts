// Saving a work of St. Bonaventure in the Quaracchi edition (see
// core/quaracchi_works.ts and cli/commands/import_quaracchi.command.ts), or
// of St. Albert in Borgnet's (core/albert_works.ts), as
// actions: its book (in Latin) and pages, then, once the book is saved, how
// its pages are cited and the names of its parts, and the citations extracted
// from its footnotes (each in its footnote block, see placeCitations). Pure
// functions; actions/app_actions.ts carries the actions out.
import type { AppAction, AppActionStep, ActionResultsTbl } from '../actions/app_actions.ts';
import type { Page } from '../types.ts';
import type { PartName } from './book_part_names.ts';
import { placeCitations } from './footnote_extraction.ts';
import type { ExtractedCitations } from './ocred_book_import.ts';
import type { PlacedCitation } from './footnote_extraction.ts';
import { archiveUrl, BONAVENTURE, type QuaracchiWork } from './quaracchi_works.ts';
import type { CitationPart } from './summa_thml.ts';

const log = (...data: unknown[]): AppAction => ({ cmd: 'log', data });

const succeeded = (results: ActionResultsTbl, id: string) => results[id]?.success === true;

// extracted: null to save no citations (saving the pages deletes those of
// their footnotes before: see --reuse-answers); inline: the citations read in
// its text (see core/inline_citations.ts), saved with its footnotes', or
// null for none (all its citations are replaced together)
export const importQuaracchiWorkActions = (
  work: QuaracchiWork, pages: Page[], places: { pageNumber: number, parts: CitationPart[] }[],
  names: PartName[], extracted: ExtractedCitations | null, inline: PlacedCitation[] | null = null,
): AppActionStep[] => {
  const footnotes            = extracted === null
    ? { placed: [], unplaced: [] }
    : placeCitations(pages, extracted.citations);
  const placed               = [...footnotes.placed, ...(inline ?? [])];
  const unplaced             = footnotes.unplaced;
  const saving               = extracted !== null || inline !== null;
  const saved                = (id: string, step: AppAction) => (results: ActionResultsTbl) => (
    succeeded(results, id) ? step : null
  );

  return [
    ...(extracted?.failedPages ?? []).map((f) => log(`${ work.id }: page ${ f.page } failed: ${ f.error }`)),
    {
      id:   'saveBook',
      cmd:  'modelAction',
      data: {
        model:  'Books',
        act:    'saveBook',
        params: [
          {
            id:       work.id,
            title:    work.title,
            author:   work.author ?? BONAVENTURE,
            url:      archiveUrl(work) ?? null,
            language: work.language ?? 'la',
          },
          pages,
        ],
      },
    },
    saved('saveBook', {
      id:   'savePlaces',
      cmd:  'modelAction',
      data: { model: 'BookPagesToCitations', act: 'replacePageCitations', params: [work.id, places] },
    }),
    saved('saveBook', {
      id:   'saveNames',
      cmd:  'modelAction',
      data: { model: 'BookPartNames', act: 'replacePartNames', params: [work.id, names] },
    }),
    ...(!saving ? [] : [saved('saveBook', {
      id:   'saveCitations',
      cmd:  'modelAction',
      data: { model: 'ExtractedCitations', act: 'replaceExtractedCitations', params: [work.id, placed] },
    })]),
    ...unplaced.map((c) => log(
      `${ work.id }: page ${ c.source.footnotePage } has no Footnote block for "${ c.raw.slice(0, 60) }"`
    )),
    (results) => log({
      work:      work.id,
      pages:     results['saveBook']?.result ?? results['saveBook']?.errorMessage ?? null,
      places:    results['savePlaces']?.result ?? null,
      names:     results['saveNames']?.result ?? null,
      citations: results['saveCitations']?.result ?? (saving ? null : 'kept'),
      inline:    inline?.length ?? 0,
      unplaced:  unplaced.length,
    }),
  ];
};
