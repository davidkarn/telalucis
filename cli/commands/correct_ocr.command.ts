// Correct the words OCR misread in surya results (see core/ocr_correction.ts),
// before they're imported: for Latin, by the Latin of Aquinas's works (the
// Opera Omnia mirror) and the words of the results given, all together (a
// series' volumes: the more, the better it knows the series' abbreviations
// and names). Each results.json is kept as it was read, the first time, in
// results.uncorrected.json beside it, and corrected from that again when run
// again; its corrections are listed in corrections.tsv beside it (page, the
// word read, the word now).
//   npm run cli -- correct-ocr <results.json or its folder>... [--reference <folder>] [--keep-forms]
//     [--forms <file>] [--dry-run] [--show <count>]
// --keep-forms: correct no word that is a Latin form or a medieval spelling of
// one (see keptWords: for the Patrologia Latina, where correcting them by
// their context turned "hec" into "hoc", "precessit" into "processit").
// --reference: the Opera Omnia mirror (../AquinasOperaOmnia). --forms: Latin
// words in all their forms, from Wiktionary, which aren't corrected though
// neither text has them ("lapsurus", "nanus"; the learnlatin project's
// forms_index.json, used when there). --dry-run:
// write nothing. --show: list the commonest corrections (30).
import fs from 'node:fs/promises';
import { existsSync } from 'node:fs';
import path from 'node:path';
import { Command, CommandRunner, Option } from 'nest-commander';
import {
  NO_LEXICON, correctedHtml, emptyCounts, isVernacular, keptWords, ocrModel, type OcrChange,
} from '../../core/ocr_correction.ts';
import type { SuryaPage } from '../../core/book_pages.ts';
import {
  AQUINAS_DIR, LATIN_FORMS, countPages, latinForms, latinReference, suryaBook,
} from '../../lib/ocr_correction.ts';

type Options = { reference?: string, forms?: string, dryRun?: boolean, show?: number, keepForms?: boolean };

const ORIGINAL = 'results.uncorrected.json';

// A results file given, or the one in a folder given
const resultsFile = (given: string): string => (
  given.endsWith('.json') ? given : path.join(given, 'results.json')
);

@Command({
  name:        'correct-ocr',
  arguments:   '<results...>',
  description: 'Correct words OCR misread in surya results (Latin), before importing them',
})
export class CorrectOcrCommand extends CommandRunner {
  @Option({ flags: '--reference <folder>', description: `the Opera Omnia mirror (${ AQUINAS_DIR })` })
  parseReference(value: string): string {
    return value;
  }

  @Option({ flags: '--forms <file>', description: `Latin words' forms, from Wiktionary (${ LATIN_FORMS })` })
  parseForms(value: string): string {
    return value;
  }

  @Option({ flags: '--keep-forms', description: 'correct no word that is a Latin form, or a medieval spelling of one' })
  parseKeepForms(): boolean {
    return true;
  }

  @Option({ flags: '--dry-run', description: 'write nothing' })
  parseDryRun(): boolean {
    return true;
  }

  @Option({ flags: '--show <count>', description: 'list the commonest corrections (30)' })
  parseShow(value: string): number {
    const n = Number(value);
    if (!Number.isInteger(n) || n < 0) {
      throw new Error('--show must be a whole number');
    }
    return n;
  }

  async run(params: string[], options: Options = {}): Promise<void> {
    const files   = params.map(resultsFile);
    const missing = files.filter((f) => !existsSync(f));
    if (missing.length > 0) {
      throw new Error(`No results at ${ missing.join(', ') }`);
    }

    console.log('Counting the reference\'s words...');
    const reference = await latinReference(options.reference ?? AQUINAS_DIR);

    // each file as it was OCR'd, and all their words
    console.log(`Counting the words of ${ files.length } results...`);
    const corpus                                                                    = emptyCounts();
    const books: { file: string, json: string, name: string, pages: SuryaPage[] }[] = [];
    for (const file of files) {
      const original        = path.join(path.dirname(file), ORIGINAL);
      const json            = await fs.readFile(existsSync(original) ? original : file, 'utf8');
      const { name, pages } = suryaBook(json);
      countPages(corpus, pages);
      books.push({ file, json, name, pages });
    }

    const formsFile = options.forms ?? LATIN_FORMS;
    const forms     = existsSync(formsFile) ? await latinForms(formsFile) : NO_LEXICON;
    console.log(existsSync(formsFile)
      ? `${ forms.words.size } Latin forms from ${ formsFile }`
      : `No Latin forms at ${ formsFile }: correcting without them`);

    const model = ocrModel(reference, corpus, forms);
    if (options.keepForms === true) {
      model.kept = keptWords(forms, corpus);
      console.log(`${ model.kept.size } words kept as read`);
    }
    const all   = new Map<string, number>();

    for (const { file, json, name, pages } of books) {
      const listed: string[] = [];
      let changed            = 0;
      let words              = 0;

      // a page in Italian or French isn't corrected by Latin's words
      const latin = pages.filter((page) => !isVernacular(page.blocks.map((b) => b.html ?? '').join(' ')));
      console.log(`${ file }: ${ pages.length - latin.length } pages not Latin, left as read`);

      for (const page of latin) {
        for (const block of page.blocks) {
          const { html, changes } = correctedHtml(model, block.html ?? '');
          block.html              = html;
          words                  += (html.match(/\p{L}+/gu) ?? []).length;
          changed                += changes.length;
          changes.forEach((c: OcrChange) => {
            listed.push(`${ page.page }\t${ c.from }\t${ c.to }`);
            const key = `${ c.from.toLowerCase() } -> ${ c.to.toLowerCase() }`;
            all.set(key, (all.get(key) ?? 0) + 1);
          });
        }
      }

      const percent = words > 0 ? (100 * changed / words).toFixed(2) : '0';
      console.log(`${ file }: ${ changed } words corrected of ${ words } (${ percent }%)`);

      if (options.dryRun !== true) {
        const original = path.join(path.dirname(file), ORIGINAL);
        if (!existsSync(original)) {
          await fs.writeFile(original, json);
        }
        await fs.writeFile(file, JSON.stringify({ [name]: pages }));
        await fs.writeFile(path.join(path.dirname(file), 'corrections.tsv'), `${ listed.join('\n') }\n`);
      }
    }

    const show = options.show ?? 30;
    if (show > 0) {
      console.log('\nThe commonest corrections:');
      [...all].sort((a, b) => b[1] - a[1]).slice(0, show)
        .forEach(([key, count]) => console.log(`  ${ key }  ${ count }`));
    }
  }
}
