// A note's file in the vault: its frontmatter (its id and version there, to
// sync it by; its tags; and where it's from, which the API keeps), the text
// it quotes (as a callout, which the API keeps: a change to it isn't sent),
// and its text, as Markdown; and such a file read back.
import type { ServerNote } from './types.ts';

// The frontmatter's keys the plugin keeps
export const ID_KEY = 'tl_id';
export const VERSION_KEY = 'tl_version';

const QUOTE_START = '> [!quote]';

// A value as YAML (JSON is YAML)
const yamlOf = (value: unknown): string => JSON.stringify(value);

// Where a note's book is, as its file says it
const placeOf = (note: ServerNote): string => {
  const page = note.printedPageNumber || (note.pageNumber === null ? '' : String(note.pageNumber));
  return [note.bookTitle || note.kindle?.title || '', page.length > 0 ? `p. ${ page }` : '']
    .filter((p) => p.length > 0)
    .join(', ');
};

// A note's file: text is its Markdown as the vault has it; link, its page
// on the site (null for a note on no book)
export const noteFileText = (note: ServerNote, text: string, link: string | null): string => {
  const author                      = note.bookAuthor || note.kindle?.author || '';
  const fields: [string, unknown][] = [
    [ID_KEY, note.id],
    [VERSION_KEY, note.version],
    ['tags', note.tags],
    ['created', note.createdAt],
    ...(placeOf(note).length > 0 ? [['source', placeOf(note)] as [string, unknown]] : []),
    ...(author.length > 0 ? [['author', author] as [string, unknown]] : []),
    ...(link === null ? [] : [['link', link] as [string, unknown]]),
  ];
  const quote                       = note.quote.length > 0
    ? [`${ QUOTE_START } ${ placeOf(note) }`, ...note.quote.split('\n').map((l) => `> ${ l }`.trimEnd()), '']
    : [];

  return [
    '---',
    ...fields.map(([k, v]) => `${ k }: ${ yamlOf(v) }`),
    '---',
    ...quote,
    text.trim(),
    '',
  ].join('\n');
};

export type NoteFile = {
  // its note's id (undefined for a file not synced yet)
  id: string | undefined,
  tags: string[],
  // its text, without its frontmatter and quote
  text: string,
};

const tagsOf = (raw: unknown): string[] => (
  (Array.isArray(raw) ? raw : typeof raw === 'string' ? raw.split(/[,\s]+/) : [])
    .filter((t): t is string | number => typeof t === 'string' || typeof t === 'number')
    .map((t) => String(t).replace(/^#/, '').trim())
    .filter((t) => t.length > 0)
);

// A file read: its frontmatter by parseYaml (Obsidian's), its quote left out
export const parseNoteFile = (content: string, parseYaml: (yaml: string) => unknown): NoteFile => {
  const m      = /^---\r?\n([\s\S]*?)\r?\n---\r?\n?/.exec(content);
  const parsed = m === null ? null : (() => {
    try {
      return parseYaml(m[1]!);
    }
    catch {
      return null;
    }
  })();
  const fm     = (typeof parsed === 'object' && parsed !== null ? parsed : {}) as Record<string, unknown>;
  const id     = fm[ID_KEY];
  const lines  = (m === null ? content : content.slice(m[0].length)).split(/\r?\n/);
  const quoted = lines[0]?.startsWith(QUOTE_START) === true ? lines.findIndex((l) => !l.startsWith('>')) : 0;
  const rest   = quoted === -1 ? [] : lines.slice(quoted);

  return {
    id:   (typeof id === 'string' && /^\d+$/.test(id)) || (typeof id === 'number' && Number.isSafeInteger(id))
      ? String(id)
      : undefined,
    tags: tagsOf(fm['tags']),
    text: rest.join('\n').trim(),
  };
};
