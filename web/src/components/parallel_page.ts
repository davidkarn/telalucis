// A page shown with a parallel text beside it (its original, a translation, another version):
// rows each of some of the page's blocks and the parallel blocks beside them (see
// core/parallel_rows.ts), the two side by side, or one above the other in a narrow column;
// then the parallel blocks matched only to the page as a whole, and the credit the text needs.
// The parallel text's blocks are fetched for the page; while they load, the page is shown alone.
// alone: the parallel text's blocks shown in place of the page's, in their order.
import { createElement as __, type ReactNode } from 'react'
import { useQuery } from '@tanstack/react-query';
import { match, P } from 'ts-pattern';
import './parallel_page.scss';
import { type BookPage, type PageBlock, type ParallelText } from '../api';
import { parallelPageQuery } from '../queries';
import { safeHtml } from '../core/safe_html';
import { parallelRows } from '../../../core/parallel_rows';
import { markWords } from '../../../core/latin_words';

const languageNames = new Intl.DisplayNames(['en'], {type: 'language'});

// A language's name in English ("la": Latin), or its code when it has none
export const languageName = (code: string): string => {
  try {
    return languageNames.of(code) ?? code;
  }
  catch {
    return code;
  }
};

// What a parallel text is called in the choice of texts: its language and how it stands to the
// book's ("Latin (original)"), with its title or translator when it has them
export const parallelTextLabel = (text: ParallelText): string => {
  const how = match(text.relation)
    .with('original', () => 'original')
    .with('translation', () => text.translator === null ? 'translation' : `tr. ${text.translator}`)
    .with('version', () => text.title ?? 'another version')
    .exhaustive();

  return `${languageName(text.language)} (${how})`;
};

export function ParallelPageView({bookId, page, text, alone, renderBlock}: {
  bookId: string,
  page: BookPage,
  text: ParallelText,
  // the parallel text shown in place of the page, not beside it
  alone: boolean,
  // a block of the page, as the page shows it alone (with its footnotes' citations)
  renderBlock: (block: PageBlock, key: number) => ReactNode,
}) {
  const parallel = useQuery(parallelPageQuery(bookId, text.id, page.pageNumber));
  // the page's blocks but its running headers (shown above it), by their places on the page
  const shown    = page.blocks.flatMap((block, position) => (
    block.label === 'PageHeader' ? [] : [{block, position}]
  ));
  const byPlace  = new Map(shown.map(({block, position}) => [position, block]));
  const lang     = text.language;
  // a Latin text's words marked to look them up (see latin_words.ts)
  const latin    = lang === 'la' ? {'data-latin-source': 'parallel'} : {};
  const html     = (h: string) => ({__html: lang === 'la' ? markWords(safeHtml(h)) : safeHtml(h)});

  return match({parallel, alone})
    .with({parallel: {data: P.nonNullable}, alone: true}, ({parallel: {data}}) => (
      __('article', {className: 'page parallel-alone', lang, ...latin},
        data.blocks.map((block, j) => (
          __('div', {key: j, className: 'block', dangerouslySetInnerHTML: html(block.html)})
        )),
        data.blocks.length === 0 && __('p', {className: 'muted parallel-none'},
          `No ${languageName(lang)} for this page.`
        ),
        __(ParallelCredit, {text}),
      )
    ))
    .with({parallel: {data: P.nonNullable}}, ({parallel: {data}}) => {
      const {rows, unaligned} = parallelRows(shown.map((s) => s.position), data.blocks);

      return __('article', {className: 'page parallel-page'},
        rows.map((row, i) => (
          __('div', {key: i, className: 'parallel-row' + (row.parallel.length === 0 ? ' alone' : '')},
            __('div', {className: 'parallel-primary'},
              row.positions.map((p) => renderBlock(byPlace.get(p)!, p))
            ),
            row.parallel.length > 0 && __('div', {className: 'parallel-text', lang, ...latin},
              row.parallel.map((h, j) => (
                __('div', {key: j, className: 'block', dangerouslySetInnerHTML: html(h)})
              ))
            ),
          )
        )),
        unaligned.length > 0 && __('div', {className: 'parallel-unaligned', lang, ...latin},
          unaligned.map((h, j) => (
            __('div', {key: j, className: 'block', dangerouslySetInnerHTML: html(h)})
          ))
        ),
        data.blocks.length === 0 && __('p', {className: 'muted parallel-none'},
          `No ${languageName(lang)} for this page.`
        ),
        __(ParallelCredit, {text}),
      );
    })
    .otherwise(({parallel: {error}}) => (
      __('article', {className: 'page'},
        error !== null
          ? __('p', {className: 'error'}, `Couldn't load the ${languageName(lang)}: `, error.message)
          : __('p', {className: 'muted parallel-loading'}, `Loading the ${languageName(lang)}…`),
        shown.map(({block, position}) => renderBlock(block, position)),
      )
    ));
}

// Where the parallel text comes from, and the credit and license it's shown under
function ParallelCredit({text}: {text: ParallelText}) {
  return (
    __('p', {className: 'parallel-credit muted'},
      text.attribution ?? `${languageName(text.language)} text from ${text.source}.`,
      text.edition !== null && ` Edition: ${text.edition}.`,
      text.license !== null && ` Licensed ${text.license}.`,
      text.url !== null && [' ', __('a', {key: 'source', href: text.url, rel: 'noreferrer', target: '_blank'}, 'Source')],
    )
  );
}
