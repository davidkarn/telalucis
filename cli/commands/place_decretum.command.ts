// Place the pages of Gratian's Decretum, held as a work of the Patrologia
// Latina (PL 187, imported by import-patrologia), by distinction, cause,
// question and canon, from its running heads and headings (see
// core/decretum_places.ts), beside their places by volume and column; then
// link the citations of it again, at those places (see
// core/decretum_citations.ts): those linked to it before but by volume and
// column are unlinked first, so they're read again.
//   npm run cli -- place-decretum [--dry-run]
// --dry-run: read the places and report them, without saving.
import { Inject } from '@nestjs/common';
import { sql, type Kysely } from 'kysely';
import { Command, CommandRunner, Option } from 'nest-commander';
import { executeActions } from '../../actions/app_actions.ts';
import { DB } from '../../api/database.module.ts';
import type { Database } from '../../api/database.ts';
import { GRATIAN_DECRETUM_ID } from '../../core/citation_relinking.ts';
import { decretumPlaces } from '../../core/decretum_places.ts';
import { linkUnlinkedCitations, relinkSummary } from '../../lib/citation_relinking.ts';
import { findCitedPages } from '../../model/book_pages_to_citations.ts';
import { CitationsBookPagesActions } from '../../model/citations_book_pages.ts';
import { PageCitedCountsCacheActions } from '../../model/page_cited_counts_cache.ts';

type Options = { dryRun?: boolean };

@Command({
  name:        'place-decretum',
  description: 'Place the pages of Gratian\'s Decretum (PL 187) by distinction, cause and question',
})
export class PlaceDecretumCommand extends CommandRunner {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {
    super();
  }

  @Option({ flags: '--dry-run', description: 'read the places and report them, without saving' })
  parseDryRun(): boolean {
    return true;
  }

  async run(_params: string[], options: Options = {}): Promise<void> {
    const blocks = await this.db.selectFrom('page_blocks')
      .select(['page_number', 'label', 'html'])
      .where('book_id', '=', GRATIAN_DECRETUM_ID)
      .orderBy('page_number').orderBy('position')
      .execute();
    const numbers = [...new Set(blocks.map((b) => b.page_number))];
    const pages   = numbers.map((pageNumber) => ({ pageNumber, blocks: blocks.filter((b) => b.page_number === pageNumber) }));
    const { places, doubtful } = decretumPlaces(pages);
    const kept    = (await findCitedPages(this.db, GRATIAN_DECRETUM_ID))
      .filter((p) => p.parts[0]?.type === 'volume')
      .map((p) => ({ pageNumber: p.pageId, parts: p.parts }));
    const placed  = new Set(places.map((p) => p.pageNumber));

    console.log(`${ pages.length } pages, ${ places.length } places (${ pages.length - placed.size } pages without one), `
      + `${ doubtful.length } heads or headings not taken; ${ kept.length } places by column kept`);
    if (options.dryRun === true) {
      return;
    }

    await executeActions(this.db, [{
      cmd:  'modelAction',
      data: { model: 'BookPagesToCitations', act: 'replacePageCitations', params: [GRATIAN_DECRETUM_ID, [...kept, ...places]] },
    }]);

    // its citations linked but by its volume and column (as the Patrologia
    // Latina's are), to be read again at its places now
    const cleared = await sql`update citations set reference_book_id = null
      where reference_book_id = ${ GRATIAN_DECRETUM_ID }
        and not exists (select 1 from citation_groups g where g.citation_id = citations.id and g.part1_type = 'volume')`.execute(this.db);
    await CitationsBookPagesActions.refreshCitedBook(this.db, GRATIAN_DECRETUM_ID);
    await PageCitedCountsCacheActions.clearCachedCountsOf(this.db, [GRATIAN_DECRETUM_ID]);
    console.log(`unlinked ${ cleared.numAffectedRows ?? 0 } citations of it, to be read again`);
    console.log('citations of it:', relinkSummary(await linkUnlinkedCitations(this.db, { bookIds: [GRATIAN_DECRETUM_ID] })));
  }
}
