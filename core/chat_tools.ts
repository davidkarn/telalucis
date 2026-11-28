// The search tool the chat's model can call (see api/chats.service.ts): after
// the passages found for the reader's message, it may search the collection
// again, a few times at most, with its own words and limited to an author's
// works, a category's (see migrations/0038_create_categories.ts) or books by
// title. Pure functions: the tool's definition, reading the model's call,
// and what it's told of what was found.
import { MAX_SEARCHES, passagesPart, type ChatPassage } from './chats.ts';

export { MAX_SEARCHES };

// The passages a search gives the model
export const TOOL_SEARCH_LIMIT = 8;

export const SEARCH_TOOL_NAME = 'search_passages';

export const SEARCH_MODES = ['both', 'meaning', 'words'] as const;
export type SearchMode = typeof SEARCH_MODES[number];

// A search the model asked for. author, category, title: limits to the
// works of authors going by that name, in that category (or by authors or in
// journals in it), or with that in their titles; all those given at once.
export type ToolSearch = {
  query: string, mode: SearchMode, author?: string, category?: string, title?: string,
};

// The tool, in OpenAI's form (as OpenRouter takes it)
export const SEARCH_TOOL = {
  type:     'function',
  function: {
    name:        SEARCH_TOOL_NAME,
    description: 'Search the collection for more passages, when those given don\'t answer the '
      + 'question well enough. Returns numbered passages to cite like the others.',
    parameters: {
      type:                 'object',
      additionalProperties: false,
      required:             ['query'],
      properties:           {
        query: {
          type:        'string',
          description: 'What to look for, in the words the texts would use: a claim, a question or '
            + 'its terms, in English, or in Latin for the Latin texts ("species intelligibilis").',
        },
        mode: {
          type:        'string',
          enum:        [...SEARCH_MODES],
          description: 'meaning: passages about the query, whatever their words; words: passages '
            + 'with all its words (for a term or a name); both (the default).',
        },
        author: {
          type:        'string',
          description: 'Only the works of the author going by this name ("Bonaventure").',
        },
        category: {
          type:        'string',
          description: 'Only works in this category, or by authors or in journals in it: a school '
            + '("Thomism"), an era ("High Scholastic"), a religious order ("Dominican"), a '
            + 'subject ("Moral theology"), a genre ("Commentary"), a language ("Latin").',
        },
        title: {
          type:        'string',
          description: 'Only books with this in their title ("Summa contra Gentiles").',
        },
      },
    },
  },
} as const;

const optionalText = (value: unknown): string | undefined => (
  typeof value === 'string' && value.trim().length > 0 ? value.trim() : undefined
);

// The search the model's call asks for, from its arguments (JSON); or what's
// wrong with them, to tell it
export const toolSearch = (args: string): ToolSearch | { error: string } => {
  let parsed: unknown;
  try {
    parsed = JSON.parse(args.trim().length > 0 ? args : '{}');
  }
  catch {
    return { error: 'The arguments weren\'t JSON.' };
  }

  const given = typeof parsed === 'object' && parsed !== null ? parsed as Record<string, unknown> : {};
  const query = optionalText(given.query);
  const mode  = SEARCH_MODES.find((m) => m === given.mode) ?? 'both';

  if (query === undefined) {
    return { error: 'Give a query to search for.' };
  }
  else {
    const author   = optionalText(given.author);
    const category = optionalText(given.category);
    const title    = optionalText(given.title);

    return {
      query, mode,
      ...(author === undefined ? {} : { author }),
      ...(category === undefined ? {} : { category }),
      ...(title === undefined ? {} : { title }),
    };
  }
};

export const isLimited = (search: ToolSearch): boolean => (
  search.author !== undefined || search.category !== undefined || search.title !== undefined
);

// Words of a name that don't tell it apart, left out when matching names:
// "St. Bonaventure" is Bonaventure's
const NAME_FILLER = new Set(['st', 'saint', 'san', 'santo', 'sanctus', 'blessed', 'bl', 'pope',
  'cardinal', 'fr', 'father', 'rev', 'the', 'of', 'de', 'di', 'von', 'van', 'and']);

// The words of a name or title a match needs, each in one of the names (or
// the title) matched, ignoring case
export const nameWords = (name: string): string[] => (
  name.toLowerCase().split(/[^\p{L}\p{N}]+/u)
    .filter((w) => w.length > 1 && !NAME_FILLER.has(w))
);

// What the search was limited to, as found: the authors and categories its
// names matched, and the books it came to (0 when nothing matched)
export type SearchLimits = { authors: string[], categories: string[], bookCount: number };

// What the reader is shown while the model searches
export const searchingDescription = (search: ToolSearch): string => (
  [
    `Searching for “${ search.query }”`,
    search.author === undefined ? null : `by ${ search.author }`,
    search.category === undefined ? null : `in ${ search.category }`,
    search.title === undefined ? null : `in “${ search.title }”`,
  ].filter((part) => part !== null).join(' ')
);

const listed = (names: string[]) => (names.length > 0 ? names.join('; ') : 'none');

const limitsPart = (search: ToolSearch, limits: SearchLimits | null): string => {
  if (limits === null) {
    return '';
  }
  else {
    const matched = [
      search.author === undefined ? null : `authors matched: ${ listed(limits.authors) }`,
      search.category === undefined ? null : `categories matched: ${ listed(limits.categories) }`,
      `${ limits.bookCount } books searched`,
    ].filter((part) => part !== null);

    return `(${ matched.join('. ') }.)\n\n`;
  }
};

// What the model is told a search found: what it was limited to, and the
// passages, those it was given before named only by their numbers
export const toolResult = (
  search: ToolSearch, limits: SearchLimits | null, found: ChatPassage[], givenBefore: Set<number>,
): string => {
  const fresh = found.filter((p) => !givenBefore.has(p.n));
  const again = found.filter((p) => givenBefore.has(p.n)).map((p) => p.n);

  if (limits !== null && limits.bookCount === 0) {
    return limitsPart(search, limits) + 'No books in the collection matched these limits: try '
      + 'another spelling or name, a broader category, or none.';
  }
  else if (found.length === 0) {
    return limitsPart(search, limits) + 'No passages were found: try other words.';
  }
  else {
    return limitsPart(search, limits)
      + (fresh.length > 0 ? passagesPart(fresh) : 'No new passages.')
      + (again.length > 0 ? `\n\nAlso found, given before: ${ again.join(', ') }.` : '');
  }
};

// What the model is told when its call can't be carried out
export const toolError = (message: string): string => `The search couldn't be made: ${ message }`;

// What the model is told when it has searched as often as it may
export const TOOL_LIMIT_REACHED = `You have searched ${ MAX_SEARCHES } times, as often as you may `
  + 'for this message: answer from the passages you have.';
