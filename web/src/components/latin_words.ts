// Latin text whose words can be clicked to look them up (see
// core/latin_words.ts markWords and word_popup.ts): around a page, its Latin
// blocks' words marked, a page's own text's in a block of data-latin-source
// "page" and a Latin parallel text's in one of "parallel". A word clicked opens
// its popup, with the words of its source (pageWords or parallelWords),
// requested beside the page and the parallel text themselves.
import { createElement as __, useCallback, useEffect, useState, type ReactNode } from 'react'
import type { UseQueryResult } from '@tanstack/react-query'
import { WORD_CLASS } from '../../../core/latin_words'
import type { PageWords } from '../api'
import { WordPopup } from './word_popup'
import './latin_words.scss'

export type LatinSource = 'page' | 'parallel';

// The word clicked: its element, as written, its lookup key, and its source
type Opened = { anchor: HTMLElement, text: string, wordKey: string, source: LatinSource };

export function LatinWords({sources, children}: {
  // the words of each source of Latin on the page; null for one that isn't Latin
  sources: Record<LatinSource, UseQueryResult<PageWords, Error> | null>,
  children?: ReactNode,
}) {
  const [opened, setOpened] = useState<Opened | null>(null);
  const close               = useCallback(() => setOpened(null), []);
  const words               = opened === null ? null : sources[opened.source];

  // the word open marked, as long as it's open
  useEffect(() => {
    opened?.anchor.classList.add('open');
    return () => opened?.anchor.classList.remove('open');
  }, [opened]);

  const onClick = (e: React.MouseEvent<HTMLDivElement>) => {
    const word   = (e.target as HTMLElement).closest<HTMLElement>(`.${WORD_CLASS}`);
    const source = word?.closest<HTMLElement>('[data-latin-source]')?.dataset.latinSource as LatinSource | undefined;

    if (word === null || word === undefined || source === undefined || sources[source] === null) {
      // not a word of a Latin source
    }
    else if (window.getSelection()?.isCollapsed === false) {
      // text selected, not a word clicked (see note_selection.ts)
    }
    else if (opened?.anchor === word) {
      close();
    }
    else {
      setOpened({anchor: word, text: word.textContent ?? '', wordKey: word.dataset.word ?? '', source});
    }
  };

  return (
    __('div', {className: 'latin-words', onClick},
      children,
      opened !== null && words !== null && __(WordPopup, {
        key:     `${opened.source}:${opened.wordKey}:${opened.text}`,
        anchor:  opened.anchor,
        text:    opened.text,
        wordKey: opened.wordKey,
        words,
        onClose: close,
      }),
    )
  );
}
