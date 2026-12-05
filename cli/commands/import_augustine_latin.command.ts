// Set the Latin of Augustine's works, from the Patrologia Latina (imported by
// import-patrologia), beside their English in the Nicene and Post-Nicene
// Fathers, section by section (see core/augustine_parallels.ts): the Latin of
// each chapter, numbered paragraph, letter, sermon, psalm or tractate beside
// the English page of the same one, as the English book's parallel text, its
// original. Run it again after either is imported again: it replaces each
// work's Latin. A work whose Latin is found for fewer than MIN_FOUND of its
// pages is reported and left out.
//   npm run cli -- import-augustine-latin [--only <english ids>] [--dry-run]
import { Inject } from '@nestjs/common';
import type { Kysely } from 'kysely';
import { Command, CommandRunner, Option } from 'nest-commander';
import { DB } from '../../api/database.module.ts';
import type { Database } from '../../api/database.ts';
import { textOf } from '../../core/aquinas_html.ts';
import {
  alignSections, AUGUSTINE_PAIRS, englishPlaces, latinPlaces, type AugustinePair, type EnglishPage,
  type LatinPlace,
} from '../../core/augustine_parallels.ts';
import { BookQueries } from '../../model/books.ts';
import { ParallelTextActions, ParallelTextQueries } from '../../model/parallel_texts.ts';

// The share of a work's English pages of sections that must have their Latin
// found for it to be kept
const MIN_FOUND = 0.5;

const SOURCE = 'Patrologia Latina';

// The blocks of the Latin's own text (not its running heads or footnotes)
const TEXT_LABELS = ['Text', 'SectionHeader'];

type Options = { only?: string[], dryRun?: boolean };

@Command({
  name:        'import-augustine-latin',
  description: 'Set the Latin of Augustine\'s works (Patrologia Latina) beside their English (NPNF)',
})
export class ImportAugustineLatinCommand extends CommandRunner {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {
    super();
  }

  @Option({ flags: '--only <ids>', description: 'only these English works, by id, comma-separated' })
  parseOnly(value: string): string[] {
    const ids     = value.split(',').map((id) => id.trim()).filter((id) => id.length > 0);
    const unknown = ids.filter((id) => !AUGUSTINE_PAIRS.some((p) => p.english === id));

    if (unknown.length > 0) {
      throw new Error(`no such works: ${ unknown.join(', ') } (see core/augustine_parallels.ts)`);
    }
    else {
      return ids;
    }
  }

  @Option({ flags: '--dry-run', description: 'align and report, without saving' })
  parseDryRun(): boolean {
    return true;
  }

  async run(_params: string[], options: Options = {}): Promise<void> {
    const pairs = AUGUSTINE_PAIRS.filter((p) => options.only === undefined || options.only.includes(p.english));
    const names = new Map((await BookQueries.findBookNames(this.db, pairs.flatMap((p) => [p.english, ...p.latin.map((l) => l.id)])))
      .map((b) => [b.id, b.title]));
    let kept = 0;

    for (const pair of pairs) {
      const missing = [pair.english, ...pair.latin.map((l) => l.id)].filter((id) => !names.has(id));
      if (missing.length > 0) {
        console.log(`${ pair.english }: not imported: ${ missing.join(', ') }`);
        continue;
      }

      const english   = await this.englishPages(pair.english);
      const latin     = await this.latinBlocks(pair);
      const aligned   = alignSections(english, latin);
      const share     = aligned.keyed > 0 ? aligned.pages / aligned.keyed : 0;
      const summary   = `${ pair.english }: ${ aligned.pages } of ${ aligned.keyed } pages given their Latin`
        + ` (${ Math.round(share * 100) }%), ${ aligned.latinUsed } of ${ latin.length } Latin blocks`;

      if (share < MIN_FOUND) {
        console.log(`${ summary }: too few, left out`);
      }
      else if (options.dryRun) {
        console.log(summary);
      }
      else {
        await ParallelTextActions.replaceParallelText(this.db, {
          bookId:   pair.english,
          language: 'la',
          relation: 'original',
          source:   SOURCE,
          title:    pair.latin.map((l) => names.get(l.id)).filter((t, i, all) => all.indexOf(t) === i).join('; '),
          edition:  `Migne, Patrologia Latina (${ pair.latin.map((l) => l.id.split('-')[1]).filter((v, i, all) => all.indexOf(v) === i).map((v) => `vol. ${ v }`).join(', ') })`,
        }, aligned.placed, 'en');
        kept++;
        console.log(`${ summary }: saved`);
      }
    }

    console.log(options.dryRun ? 'dry run: nothing saved' : `saved the Latin of ${ kept } works`);
  }

  // The English work's pages: their places, by their running heads (the
  // book's title, first, left out), and their blocks of text
  private async englishPages(bookId: string): Promise<EnglishPage[]> {
    const blocks = await ParallelTextQueries.findLabelledBlocks(this.db, bookId);
    const byPage = new Map<number, typeof blocks>();
    blocks.forEach((b) => byPage.set(b.pageNumber, [...(byPage.get(b.pageNumber) ?? []), b]));

    const pages  = [...byPage.entries()].sort(([a], [b]) => a - b);
    const places = englishPlaces(pages.map(([, bs]) => ({
      heads: bs.filter((b) => b.label === 'PageHeader' && b.position > 0).map((b) => textOf(b.html)),
      text:  bs.map((b) => textOf(b.html)).join(' '),
    })));

    return pages.flatMap(([pageNumber, bs], i) => {
      const text = bs.filter((b) => TEXT_LABELS.includes(b.label)).map((b) => b.position);
      return text.length === 0
        ? []
        : [{ pageNumber, place: places[i]!, from: Math.min(...text), to: Math.max(...text) }];
    });
  }

  // The Latin works' blocks of text, in order, with their places: those of
  // one book only, or taken as one of the English work's books
  private async latinBlocks(pair: AugustinePair): Promise<{ place: LatinPlace, html: string }[]> {
    const all: { place: LatinPlace, html: string }[] = [];

    for (const source of pair.latin) {
      const blocks = (await ParallelTextQueries.findLabelledBlocks(this.db, source.id))
        .filter((b) => TEXT_LABELS.includes(b.label));
      const places = latinPlaces(blocks.map((b) => textOf(b.html)));

      blocks.forEach((b, i) => {
        const { place, heading, within } = places[i]!;
        if (source.onlyBook !== undefined && place.book !== source.onlyBook) {
          return;
        }
        const { book: _book, ...rest } = place;
        const as = source.onlyBook !== undefined
          ? rest
          : source.asBook !== undefined ? { ...rest, book: source.asBook } : place;
        all.push({ place: { place: as, heading, within }, html: b.html });
      });
    }

    return all;
  }
}
