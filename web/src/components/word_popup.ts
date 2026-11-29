// A Latin word of a page, clicked (see latin_words.ts): the dictionary word it
// likeliest is (its headword, part of speech, principal parts, the form's
// parse and its meaning in brief), the others it may be, to choose from, and
// tabs of its dictionaries' entries: Lewis & Short, Wiktionary, the Lexicon of
// St. Thomas, and its inflections. Beside the word, or a sheet along the
// bottom of a narrow screen; Escape or a click outside closes it. Ported from
// learnlatin (web/src/WordPopup.tsx).
import {
  createElement as __, useEffect, useLayoutEffect, useRef, useState, type CSSProperties, type ReactNode,
  type RefObject,
} from 'react'
import { useQuery, type UseQueryResult } from '@tanstack/react-query'
import { X } from 'lucide-react'
import { match, P } from 'ts-pattern'
import {
  lookupKey, type LewisShortEntry, type LexiconEntry, type PageWords, type TokenReading,
  type WiktionaryEntry, type WordSummary,
} from '../../../core/latin_words'
import { latinWordQuery } from '../queries'
import {
  describeAnalyses, ENCLITIC, flattenSenses, meanings, plainHeadword, POS_LABEL, principalParts,
  senseTags, tidy, wordEntries, type WordEntries,
} from '../core/latin_grammar'
import { Inflections } from './inflections'
import './word_popup.scss'

type Tab = 'ls' | 'wiktionary' | 'lexicon' | 'forms';

// the Lexicon of St. Thomas first: it's the one shown unless another's chosen
const TABS: [Tab, string][] = [
  ['lexicon', 'Lexicon'], ['ls', 'Lewis & Short'], ['wiktionary', 'Wiktionary'], ['forms', 'Inflection'],
];

// The tab chosen last, so a reader after inflections (or Lewis & Short) keeps getting them
let preferredTab: Tab | null = null;

const posLabel = (pos: string): string => POS_LABEL[pos] ?? pos;

export function WordPopup({anchor, text, wordKey, words, onClose}: {
  // the word's element on the page
  anchor: HTMLElement,
  // the word as written
  text: string,
  // its lookup key whole: its key in words.tokens
  wordKey: string,
  // the words of the page it's on
  words: UseQueryResult<PageWords, Error>,
  onClose: () => void,
}) {
  const token: TokenReading | undefined = words.data?.tokens[wordKey];
  const readings                        = token?.readings ?? [];
  const [chosen, setChosen]             = useState<string | null>(null);
  const reading                         = readings.find((r) => r.wordId === chosen) ?? readings[0];
  const summary                         = reading === undefined ? undefined : words.data?.words[reading.wordId];
  const [tab, setTabState]              = useState<Tab | null>(preferredTab);
  const setTab                          = (t: Tab | null) => {
    preferredTab = t ?? preferredTab;
    setTabState(t);
  };

  const ref   = useRef<HTMLDivElement>(null);
  const style = usePlacement(anchor, ref);
  useDismiss(ref, anchor, onClose);

  return (
    __('div', {
      ref, className: 'word-popup', role: 'dialog', 'aria-modal': false, 'aria-labelledby': 'word-popup-title',
      tabIndex: -1, style,
    },
      __('button', {type: 'button', className: 'word-popup-close', onClick: onClose, 'aria-label': 'Close'},
        __(X, {'aria-hidden': true})
      ),
      __('header', {className: 'word-popup-head'},
        __('p', {className: 'word-popup-form', lang: 'la'}, text),
        match({words, summary})
          .with({summary: P.nonNullable}, ({summary}) => (
            __(WordHead, {summary, analyses: reading!.analyses, enclitic: token?.enclitic})
          ))
          .with({words: {isError: true}}, () => (
            __('p', {className: 'error', id: 'word-popup-title'}, "Couldn't look this word up.")
          ))
          .with({words: {data: undefined}}, () => (
            __('p', {className: 'muted', id: 'word-popup-title'}, 'Looking it up…')
          ))
          .otherwise(() => [
            __('h2', {key: 'title', id: 'word-popup-title'}, 'Not in the dictionaries'),
            __('p', {key: 'why', className: 'muted'}, /^\p{Lu}/u.test(text)
              ? 'Probably a proper name, or a word the dictionaries spell otherwise.'
              : 'None of the dictionaries has this form.'),
          ]),
        readings.length > 1 && __('div', {className: 'word-readings'},
          __('span', {className: 'label'}, 'Could also be'),
          __('div', {className: 'chips'},
            readings.map((r) => {
              const s = words.data?.words[r.wordId];
              return s !== undefined && __('button', {
                key:            r.wordId,
                type:           'button',
                className:      'chip' + (r.wordId === reading?.wordId ? ' on' : ''),
                'aria-pressed': r.wordId === reading?.wordId,
                onClick:        () => {
                  setChosen(r.wordId);
                  setTabState(null);
                },
              }, __('span', {lang: 'la'}, s.lemma), ' ', __('small', {}, posLabel(s.pos)));
            })
          ),
        ),
      ),
      summary !== undefined && __(WordEntriesView, {
        key: summary.id, summary, form: token?.form, tab, setTab,
      }),
    )
  );
}

// The word read: its headword and part of speech, principal parts, the
// form's parse, its enclitic, the word it's a spelling of, its meaning in brief
function WordHead({summary, analyses, enclitic}: {
  summary: WordSummary,
  analyses: string[][],
  enclitic?: string,
}) {
  const {parts, extra} = principalParts(summary);
  const parse          = describeAnalyses(analyses);
  const brief          = summary.lewisShort?.definition ?? summary.gloss;

  return [
    __('h2', {key: 'title', id: 'word-popup-title', lang: 'la'},
      summary.lemma, __('span', {className: 'pos'}, posLabel(summary.pos))
    ),
    (parts.length > 1 || extra.length > 0) && __('p', {key: 'parts', className: 'principal-parts'},
      __('span', {lang: 'la'}, parts.join(', ')),
      extra.length > 0 && __('span', {className: 'muted'}, ` · ${extra}`),
    ),
    parse.length > 0 && __('p', {key: 'parse', className: 'parse'},
      __('span', {className: 'label'}, 'This form'), parse.join(' · ')
    ),
    enclitic !== undefined && __('p', {key: 'enclitic', className: 'parse'},
      __('span', {className: 'label'}, `+ -${enclitic}`), ENCLITIC[enclitic] ?? 'enclitic'
    ),
    (summary.altOf ?? []).length > 0 && __('p', {key: 'alt', className: 'parse'},
      __('span', {className: 'label'}, 'Spelling of'),
      __('span', {lang: 'la'}, summary.altOf!.map((a) => a.lemma).join(', ')),
    ),
    brief !== undefined && __('p', {key: 'brief', className: 'short-def'}, brief),
  ];
}

// The word's entries in the dictionaries, a tab each, fetched when it's
// shown; a spelling of another word's (altOf) too, for what it lacks
function WordEntriesView({summary, form, tab, setTab}: {
  summary: WordSummary,
  // the lookup key of the form read, to mark in its inflections
  form?: string,
  tab: Tab | null,
  setTab: (tab: Tab | null) => void,
}) {
  const spelledKey = summary.altOf?.[0] === undefined ? null : lookupKey(summary.altOf[0].lemma);
  const word       = useQuery(latinWordQuery(summary.key));
  const spelled    = useQuery({...latinWordQuery(spelledKey ?? ''), enabled: spelledKey !== null});
  const loaded     = word.data !== undefined && (spelledKey === null || spelled.data !== undefined || spelled.isError);
  const entries    = loaded ? wordEntries(summary, word.data!, spelled.data ?? null) : null;

  const available: Record<Tab, boolean> = {
    ls:         (entries?.lewisShort.length ?? 0) > 0,
    wiktionary: entries?.wiktionary !== undefined,
    lexicon:    (entries?.lexicon.length ?? 0) > 0,
    forms:      entries?.paradigm !== undefined,
  };
  // the tab chosen when the word has it (a preposition has no inflections), else its first dictionary's
  const shown: Tab = tab !== null && (entries === null || available[tab])
    ? tab
    : TABS.map(([t]) => t).find((t) => available[t]) ?? 'lexicon';

  return (
    __('div', {className: 'word-popup-body'},
      __('div', {className: 'tabs', role: 'tablist', 'aria-label': 'Dictionaries'},
        TABS.map(([id, label]) => (
          __('button', {
            key:             id,
            type:            'button',
            role:            'tab',
            'aria-selected': shown === id,
            className:       shown === id ? 'on' : '',
            disabled:        entries !== null && !available[id],
            onClick:         () => setTab(id),
          }, label)
        ))
      ),
      __('div', {className: 'tab-panel', role: 'tabpanel'},
        match({word, entries})
          .with({word: {isError: true}}, () => __('p', {className: 'error'}, "Couldn't load the dictionaries' entries."))
          .with({entries: null}, () => __('p', {className: 'muted'}, 'Loading…'))
          .otherwise(({entries}) => __(TabPanel, {entries: entries!, tab: shown, summary, form}))
      ),
    )
  );
}

function TabPanel({entries, tab, summary, form}: {
  entries: WordEntries,
  tab: Tab,
  summary: WordSummary,
  form?: string,
}): ReactNode {
  return match(tab)
    .with('ls', () => (
      entries.lewisShort.length === 0
        ? __('p', {className: 'muted'}, 'No entry in Lewis & Short.')
        : __(LewisShort, {entries: entries.lewisShort, matched: summary.lewisShort?.key})
    ))
    .with('lexicon', () => (
      entries.lexicon.length === 0
        ? __('p', {className: 'muted'}, 'No entry in the Lexicon of St. Thomas.')
        : __(Lexicon, {entries: entries.lexicon})
    ))
    .with('wiktionary', () => (
      entries.wiktionary === undefined
        ? __('p', {className: 'muted'}, 'No entry in Wiktionary.')
        : __(Wiktionary, {entry: entries.wiktionary})
    ))
    .with('forms', () => (
      entries.paradigm === undefined
        ? __('p', {className: 'muted'}, "This word doesn't inflect.")
        : [
          entries.paradigm.id !== summary.id && __('p', {key: 'of', className: 'muted'},
            'Forms of ', __('span', {lang: 'la'}, entries.paradigm.canonical), ', of which this is a spelling.'
          ),
          __(Inflections, {key: 'table', entry: entries.paradigm, form}),
          __(Attribution, {key: 'credit'},
            'Inflected forms from ', wiktionaryLink(entries.paradigm.canonical, 'Wiktionary'),
            ', by its contributors, via kaikki.org (wiktextract); licensed ', ccBySa, '.',
          ),
        ]
    ))
    .exhaustive();
}

// ---------- the dictionaries ----------

const SHOWN_SENSES = 4;

// A Lewis & Short entry at Perseus, by its key
const PERSEUS_ENTRY = 'https://www.perseus.tufts.edu/hopper/text?doc=Perseus:text:1999.04.0059:entry=';

const ccBySa = __('a', {
  href: 'https://creativecommons.org/licenses/by-sa/4.0/', target: '_blank', rel: 'noreferrer',
}, 'CC BY-SA 4.0');

const wiktionaryLink = (headword: string, label: string) => (
  __('a', {
    href:   `https://en.wiktionary.org/wiki/${encodeURIComponent(plainHeadword(headword))}#Latin`,
    target: '_blank',
    rel:    'noreferrer',
  }, label)
);

function LewisShortEntryView({entry, open}: {entry: LewisShortEntry, open: boolean}) {
  const [all, setAll] = useState(false);
  const senses        = flattenSenses(entry.senses).filter((s) => tidy(s.definition).length > 0);
  const shown         = all ? senses : senses.slice(0, SHOWN_SENSES);
  const about         = [entry.itype, entry.gender?.map((g) => g[0] + '.').join(' '), entry.partOfSpeech]
    .filter((s) => s !== undefined && s.length > 0).join(' · ');

  return (
    __('details', {className: 'ls-entry', open},
      __('summary', {},
        __('span', {className: 'headword', lang: 'la'}, entry.headword),
        entry.homograph !== undefined && __('sup', {}, entry.homograph),
        about.length > 0 && __('span', {className: 'muted'}, ` ${about}`),
      ),
      entry.etymology !== undefined && __('p', {className: 'etymology'}, tidy(entry.etymology)),
      __('ol', {className: 'senses'},
        shown.map((s, i) => (
          __('li', {key: i, style: {marginInlineStart: `${(s.level - 1) * 0.9}rem`}},
            s.label !== undefined && __('b', {className: 'sense-label'}, `${s.label}.`),
            meanings(s).length > 0 && __('span', {className: 'meanings'}, meanings(s).join(', ')),
            __('span', {className: 'ls-text' + (all ? '' : ' clamp')}, tidy(s.definition)),
          )
        ))
      ),
      __('button', {type: 'button', className: 'link-button', onClick: () => setAll(!all)},
        match({all, more: senses.length > SHOWN_SENSES})
          .with({all: true}, () => 'Show less')
          .with({more: true}, () => `Show all ${senses.length} senses with citations`)
          .otherwise(() => 'Show citations')
      ),
      __('p', {className: 'source'},
        __('a', {
          href:   PERSEUS_ENTRY + encodeURIComponent(entry.key),
          target: '_blank',
          rel:    'noreferrer',
        }, 'Full entry at Perseus ↗')
      ),
    )
  );
}

function LewisShort({entries, matched}: {entries: LewisShortEntry[], matched?: string}) {
  return [
    entries.map((e, i) => __(LewisShortEntryView, {key: e.key, entry: e, open: i === 0 || e.key === matched})),
    __(Attribution, {key: 'credit'},
      'Charlton T. Lewis & Charles Short, ', __('cite', {}, 'A Latin Dictionary'),
      ' (Oxford, 1879). Digital edition from the ',
      __('a', {href: 'https://www.perseus.tufts.edu/', target: '_blank', rel: 'noreferrer'}, 'Perseus Digital Library'),
      ', Tufts University, licensed ', ccBySa, '.',
    ),
  ];
}

function Wiktionary({entry}: {entry: WiktionaryEntry}) {
  return [
    entry.head !== undefined && __('p', {key: 'head', className: 'wiktionary-head', lang: 'la'}, entry.head),
    __('ol', {key: 'senses', className: 'wiktionary-senses'},
      entry.senses.map((s, i) => (
        __('li', {key: i},
          senseTags(s.tags).length > 0 && __('span', {className: 'tags'}, senseTags(s.tags).join(', ')),
          s.glosses.join('; '),
        )
      ))
    ),
    entry.etymology !== undefined && [
      __('h3', {key: 'etymology-title', className: 'sub'}, 'Etymology'),
      __('p', {key: 'etymology', className: 'etymology'}, entry.etymology),
    ],
    (entry.ipa ?? []).length > 0 && __('p', {key: 'ipa', className: 'muted'},
      `Pronunciation: ${entry.ipa!.slice(0, 2).join(', ')}`
    ),
    __('p', {key: 'source', className: 'source'},
      wiktionaryLink(entry.canonical, `“${entry.canonical}” on Wiktionary ↗`)
    ),
    __(Attribution, {key: 'credit'},
      'From ', wiktionaryLink(entry.canonical, 'Wiktionary'), ', by its contributors; extracted by ',
      __('a', {href: 'https://kaikki.org/dictionary/Latin/', target: '_blank', rel: 'noreferrer'}, 'kaikki.org'),
      ' (wiktextract). Licensed ', ccBySa, ' and GFDL.',
    ),
  ];
}

// A sense of a Lexicon entry, as the OCR has it
type LexiconSense = {
  number?: number | string,
  definition?: string,
  examples?: { latin: string, ref?: string, work?: string }[],
};

const lexiconExamples = (examples?: LexiconSense['examples']) => (
  (examples ?? []).slice(0, 2).map((x, i) => (
    __('blockquote', {key: i, className: 'example'},
      __('span', {lang: 'la'}, x.latin),
      (x.work !== undefined || x.ref !== undefined) && __('cite', {},
        ` — ${[x.work, x.ref].filter((s) => s !== undefined).join(', ')}`
      ),
    )
  ))
);

function LexiconEntryView({entry}: {entry: LexiconEntry}) {
  const senses = (entry.senses ?? []) as LexiconSense[];

  return (
    __('div', {className: 'lexicon-entry'},
      __('p', {},
        __('span', {className: 'headword', lang: 'la'}, entry.headword),
        entry.grammar !== undefined && __('span', {className: 'muted'}, ` ${entry.grammar}`),
      ),
      entry.definition !== undefined && __('p', {}, entry.definition),
      senses.length === 0
        ? lexiconExamples(entry.examples)
        : __('ol', {className: 'senses'},
          senses.map((s, i) => (
            __('li', {key: i},
              s.number !== undefined && __('b', {className: 'sense-label'}, `${s.number}.`),
              ' ', s.definition,
              lexiconExamples(s.examples),
            )
          ))
        ),
    )
  );
}

function Lexicon({entries}: {entries: LexiconEntry[]}) {
  return [
    entries.map((e, i) => __(LexiconEntryView, {key: i, entry: e})),
    __(Attribution, {key: 'credit'},
      'Roy J. Deferrari & Sister M. Inviolata Barry, ', __('cite', {}, 'A Lexicon of Saint Thomas Aquinas'),
      ' (Washington: Catholic University of America Press, 1948–1949). Text from a scanned copy; errors from ',
      'character recognition may remain.',
    ),
  ];
}

function Attribution({children}: {children?: ReactNode}) {
  return __('footer', {className: 'attribution'}, __('span', {className: 'label'}, 'Source'), ' ', children);
}

// ---------- placement ----------

// Escape, or a click outside it but on the word, closes the popup; focus
// moves into it, and back to the word when it closes
const useDismiss = (ref: RefObject<HTMLDivElement | null>, anchor: HTMLElement, onClose: () => void) => {
  useEffect(() => {
    ref.current?.focus({preventScroll: true});
    const onKey  = (e: KeyboardEvent) => {
      if (e.key === 'Escape') {
        onClose();
      }
    };
    const onDown = (e: PointerEvent) => {
      const target = e.target as Node;
      if (!ref.current?.contains(target) && !anchor.contains(target)) {
        onClose();
      }
    };

    addEventListener('keydown', onKey);
    addEventListener('pointerdown', onDown);
    return () => {
      removeEventListener('keydown', onKey);
      removeEventListener('pointerdown', onDown);
    };
  }, [ref, anchor, onClose]);
};

// Narrower than this, the popup is a sheet along the bottom (word_popup.scss)
const SHEET_WIDTH = 640;
const GAP         = 8;
const MARGIN      = 12;

// The room below a word that's enough for its popup, not to open above it
const WANTED_HEIGHT = 400;

// Where the popup goes: below the word, or above it when there's more room
// there (below the site header), as wide as fits up to 28rem. The side it
// opens on it keeps, as it's placed again when the page scrolls or its
// contents change (a tab chosen).
const usePlacement = (anchor: HTMLElement, ref: RefObject<HTMLDivElement | null>): CSSProperties => {
  const [style, setStyle] = useState<CSSProperties>({visibility: 'hidden'});
  const side              = useRef<'below' | 'above' | null>(null);

  useLayoutEffect(() => {
    let frame   = 0;
    const place = () => {
      const r      = anchor.getBoundingClientRect();
      const header = document.querySelector('header.site-header')?.getBoundingClientRect().bottom ?? 0;
      const width  = Math.min(448, innerWidth - MARGIN * 2);
      const left   = Math.min(Math.max(MARGIN, r.left + r.width / 2 - width / 2), innerWidth - width - MARGIN);
      const below  = innerHeight - r.bottom - GAP - MARGIN;
      const above  = r.top - GAP - Math.max(MARGIN, header + GAP);

      // chosen before its entries load, by the room for them
      side.current ??= below >= WANTED_HEIGHT || below >= above ? 'below' : 'above';

      if (innerWidth < SHEET_WIDTH) {
        setStyle({});
      }
      else if (side.current === 'below') {
        setStyle({left, width, top: r.bottom + GAP, maxHeight: below});
      }
      else {
        setStyle({left, width, bottom: innerHeight - r.top + GAP, maxHeight: above});
      }
    };
    const schedule = () => {
      cancelAnimationFrame(frame);
      frame = requestAnimationFrame(place);
    };
    const observer = new MutationObserver(schedule);

    place();
    if (ref.current !== null) {
      observer.observe(ref.current, {childList: true, subtree: true});
    }
    addEventListener('scroll', schedule, {passive: true, capture: true});
    addEventListener('resize', schedule);
    return () => {
      observer.disconnect();
      cancelAnimationFrame(frame);
      removeEventListener('scroll', schedule, {capture: true});
      removeEventListener('resize', schedule);
    };
  }, [anchor, ref]);

  return style;
};
