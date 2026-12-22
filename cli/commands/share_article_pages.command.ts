// Put right the journal articles imported before a page where one article
// ends and the next starts partway down was put in both (see withSharedPages
// in core/journal_articles.ts): such a page was the next article's whole, the
// end of the one before at its top. Each article starting under the end of
// the one before is found by its title's heading (sharedPageMove), and that
// end is moved onto a page of its own in the article before, with its
// footnotes and their citations, the page's running heads copied
// (SharedArticlePageActions.moveArticleEnd). The two books' passages are cut
// again, without embeddings: index-passages --embed-only embeds them. A quick
// sync (sync-books --new) doesn't see the change: sync-books --changed does.
// --dry-run: show what would be moved, moving nothing; --journal: of that
// journal (journals.id) only; --limit: at most this many moves.
//   npm run cli -- share-article-pages [--dry-run] [--journal <id>] [--limit <n>]
import { Inject } from '@nestjs/common';
import type { Kysely } from 'kysely';
import { Command, CommandRunner, Option } from 'nest-commander';
import { DB } from '../../api/database.module.ts';
import type { Database } from '../../api/database.ts';
import { sharedPageMove, type SharedPageMove } from '../../core/journal_articles.ts';
import { bookPassages } from '../../core/passages.ts';
import { PassageActions, PassageQueries } from '../../model/passages.ts';
import { SharedArticlePageActions, SharedArticlePageQueries } from '../../model/shared_article_pages.ts';

type Options = { dryRun?: boolean, journal?: string, limit?: number };

const text = (html: string) => html.replace(/<[^>]*>/g, ' ').replace(/\s+/g, ' ').trim();

@Command({
  name:        'share-article-pages',
  description: "move the end of a journal article saved atop the next one's first page onto a page of its own",
})
export class ShareArticlePagesCommand extends CommandRunner {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {
    super();
  }

  @Option({ flags: '--dry-run', description: 'show what would be moved, moving nothing' })
  parseDryRun(): boolean {
    return true;
  }

  @Option({ flags: '--journal <id>', description: "only this journal's articles (journals.id)" })
  parseJournal(value: string): string {
    return value;
  }

  @Option({ flags: '--limit <n>', description: 'at most this many moves' })
  parseLimit(value: string): number {
    const n = Number(value);

    if (!Number.isInteger(n) || n < 1) {
      throw new Error(`--limit must be a whole number, 1 or more, not ${ value }`);
    }
    else {
      return n;
    }
  }

  async run(_: string[], options: Options = {}): Promise<void> {
    const issues  = await SharedArticlePageQueries.findIssueArticles(this.db, options.journal);
    const limit   = options.limit ?? Infinity;
    const changed = new Set<string>();
    let moves     = 0;
    let articles  = 0;

    for (const issue of issues) {
      articles += issue.articles.length;

      for (const [i, after] of issue.articles.entries()) {
        const before = issue.articles[i - 1];
        const page   = before === undefined || moves >= limit
          ? undefined : await SharedArticlePageQueries.findPage(this.db, after.bookId, after.firstPage);
        const move   = page === undefined || before === undefined
          ? null : sharedPageMove(before, after, page.blocks, page.printedPageNumber);

        if (move !== null && page !== undefined) {
          moves++;
          this.show(move, page.blocks, moves);
          if (!options.dryRun) {
            await SharedArticlePageActions.moveArticleEnd(this.db, move);
            changed.add(move.fromBookId).add(move.toBookId);
          }
        }
      }
    }

    for (const bookId of changed) {
      await PassageActions.replaceBookPassages(this.db, bookId, bookPassages(await PassageQueries.findPassageSource(this.db, bookId)));
    }

    console.log(`${ articles } articles in ${ issues.length } issues: `
      + `${ moves } ${ options.dryRun ? 'would have their end moved' : 'had their end moved' }`
      + (changed.size > 0
        ? `; ${ changed.size } books' passages cut again (index-passages --embed-only embeds them; `
          + 'sync-books --changed copies them)'
        : ''));
  }

  // What's moved: the first and last of it, and how many blocks; a few in full, then a line each
  private show(move: SharedPageMove, blocks: { id: string, html: string }[], n: number) {
    const moved = blocks.filter((b) => move.moved.includes(b.id)).map((b) => text(b.html));
    const kept  = blocks.filter((b) => move.kept.includes(b.id) && !move.copied.includes(b.id)).map((b) => text(b.html));

    console.log(`${ n }. ${ move.fromBookId } p. ${ move.pageNumber } -> ${ move.toBookId }: `
      + `${ moved.length } blocks moved, ${ kept.length } kept`);
    if (n <= 5) {
      console.log(`   moved: ${ moved.map((t) => `"${ t.slice(0, 60) }"`).join(' | ') }`);
      console.log(`   kept from: "${ (kept[0] ?? '').slice(0, 60) }"`);
    }
  }
}
