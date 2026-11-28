// Sorting authors, books and journals into the categories of each group that
// applies to them (see migrations/0038_create_categories.ts), with an LLM,
// from what the collection says of them (a book's title, authors and opening
// text; an author's names and works) and what the model knows. Pure
// functions; cli/commands/classify_categories.command.ts makes the requests
// and carries out the actions.
import type { AppAction } from '../actions/app_actions.ts';
import type { CategoryMemberKind } from '../api/database.ts';
import type { ORResponseFormat } from '../lib/open_router.ts';

export const DEFAULT_CATEGORY_MODEL = 'anthropic/claude-haiku-5.5';

// A group as the model is asked to sort into it: its categories each with
// its label, the names of those it's under and its own ("Philosophy /
// Metaphysics"), which the model answers with
export type GroupToClassify = {
  id: string, name: string, description: string, many: boolean,
  categories: { id: string, label: string, description: string }[],
};

// An author, book or journal to sort: its id, and what's known of it, as the
// model is shown it
export type MemberToClassify = { id: string, name: string, details: Record<string, unknown> };

// The categories of a group an author, book or journal is in (none: the
// model found none fitting, or knew too little), and why
export type Classification = {
  kind: CategoryMemberKind, memberId: string, groupId: string, categoryIds: string[], notes: string,
};

const LABEL_SEPARATOR = ' / ';

// Each category's label: its ancestors' names and its own
export const categoryLabels = (
  categories: { id: string, name: string, parent_id: string | null }[],
): Map<string, string> => {
  const byId  = new Map(categories.map((c) => [c.id, c]));
  const label = (id: string, seen: Set<string>): string => {
    const category = byId.get(id)!;

    if (category.parent_id === null || !byId.has(category.parent_id) || seen.has(category.parent_id)) {
      return category.name;
    }
    else {
      return label(category.parent_id, new Set([...seen, category.parent_id])) + LABEL_SEPARATOR
        + category.name;
    }
  };

  return new Map(categories.map((c) => [c.id, label(c.id, new Set([c.id]))]));
};

const WHAT: Record<CategoryMemberKind, string> = {
  author:  'authors. Each comes with the names it goes by and the titles of its works here',
  book:    'books (some of them journal articles). Each comes with its title, authors, '
    + 'translator and journal when it has them, and the first words of its scanned text, which '
    + 'may be OCR\'d badly or start with a title page or front matter',
  journal: 'journals. Each comes with the years of its issues here and some of its articles\' '
    + 'titles',
};

const groupPart = (group: GroupToClassify): string => (
  `## ${ group.name }\n${ group.description }\n`
  + (group.many ? 'Choose any that apply.\n' : 'Choose one at most.\n')
  + group.categories
    .map((c) => `- ${ c.label }${ c.description.length > 0 ? `: ${ c.description }` : '' }`)
    .join('\n')
);

export const classificationPrompt = (kind: CategoryMemberKind, groups: GroupToClassify[]) => (
  `You sort the ${ kind }s of a library of scanned books (mostly theology, philosophy and the
Church Fathers, many from archive.org) into categories.

You will be given a JSON array of ${ WHAT[kind] }. For each, and for each group of categories below,
choose the categories it belongs in, by what you're given and what you know of it. Choose a category
by its label exactly as written below. A category under another ("Philosophy / Metaphysics") is the
narrower: choose it rather than its parent, not both.

Leave a group's categories empty when you don't know, or none fits: a wrong category is worse than
none. Don't guess from a name alone what you have no basis for. For each group, first write notes:
a sentence on what you know of it that decides the group (dates, order, where it was written), or
why you can't tell; then choose its categories by them.

Answer for every one given, with its id exactly as given, and for every group below.

${ groups.map(groupPart).join('\n\n') }`
);

// The members as the model is given them
export const classificationRequest = (members: MemberToClassify[]): string => JSON.stringify(
  members.map((m) => ({ id: m.id, name: m.name, ...m.details })), null, 1,
);

export const classificationFormat = (groups: GroupToClassify[]): ORResponseFormat => ({
  type:        'json_schema',
  json_schema: {
    name:   'categories',
    strict: true,
    schema: {
      type:                 'object',
      additionalProperties: false,
      required:             ['results'],
      properties:           {
        results: {
          type:  'array',
          items: {
            type:                 'object',
            additionalProperties: false,
            required:             ['id', 'groups'],
            properties:           {
              id:     { type: 'string' },
              groups: {
                type:  'array',
                items: {
                  type:                 'object',
                  additionalProperties: false,
                  // notes before categories: the model says what it knows, then chooses
                  required:             ['group', 'notes', 'categories'],
                  properties:           {
                    group:      { type: 'string', enum: groups.map((g) => g.name) },
                    notes:      { type: 'string' },
                    categories: {
                      type:  'array',
                      items: {
                        type: 'string',
                        enum: [...new Set(groups.flatMap((g) => g.categories.map((c) => c.label)))],
                      },
                    },
                  },
                },
              },
            },
          },
        },
      },
    },
  },
});

const isRecord = (value: unknown): value is Record<string, unknown> => (
  typeof value === 'object' && value !== null && !Array.isArray(value)
);

const sameText = (a: string, b: string) => a.trim().toLowerCase() === b.trim().toLowerCase();

// The categories of the group the model chose, by their labels (ignoring
// case): those not of the group dropped, a category's ancestors dropped when
// it's chosen too, and only the first kept for a group of one at most
const chosenCategories = (group: GroupToClassify, labels: unknown): string[] => {
  const chosen = (Array.isArray(labels) ? labels : [])
    .filter((label): label is string => typeof label === 'string')
    .flatMap((label) => group.categories.filter((c) => sameText(c.label, label)))
    .filter((c, i, all) => all.findIndex((other) => other.id === c.id) === i);
  const narrowest = chosen.filter((c) => (
    !chosen.some((other) => other.label.startsWith(c.label + LABEL_SEPARATOR))
  ));

  return (group.many ? narrowest : narrowest.slice(0, 1)).map((c) => c.id);
};

// The model's answer checked against what was asked: a classification for
// each member and group it answered for (the first answer for each; members
// and groups not asked about dropped), and the members it left a group
// unanswered for (missing), to ask about again on another run
export const classifiedResults = (
  kind: CategoryMemberKind, members: MemberToClassify[], groups: GroupToClassify[], answer: unknown,
): { classifications: Classification[], missing: { memberId: string, group: string }[] } => {
  const results = isRecord(answer) && Array.isArray(answer.results) ? answer.results : [];
  const found   = new Map<string, Classification>();

  for (const result of results.filter(isRecord)) {
    const member = members.find((m) => m.id === String(result.id ?? '').trim());
    const asked  = Array.isArray(result.groups) ? result.groups.filter(isRecord) : [];

    for (const answered of member === undefined ? [] : asked) {
      const named = typeof answered.group === 'string' ? answered.group : '';
      const group = groups.find((g) => sameText(g.name, named));
      const key   = `${ member!.id }\n${ group?.id }`;

      if (group !== undefined && !found.has(key)) {
        found.set(key, {
          kind,
          memberId:    member!.id,
          groupId:     group.id,
          categoryIds: chosenCategories(group, answered.categories),
          notes:       typeof answered.notes === 'string' ? answered.notes.trim() : '',
        });
      }
    }
  }

  const pairs = members.flatMap((m) => groups.map((g) => ({
    key: `${ m.id }\n${ g.id }`, memberId: m.id, group: g.name,
  })));

  return {
    classifications: pairs.flatMap((p) => found.get(p.key) ?? []),
    missing:         pairs.filter((p) => !found.has(p.key))
      .map((p) => ({ memberId: p.memberId, group: p.group })),
  };
};

// Saving the classifications, and logging each member's categories, and the
// groups the model left unanswered
export const classificationActions = (
  members: MemberToClassify[], groups: GroupToClassify[], classifications: Classification[],
  missing: { memberId: string, group: string }[], model: string,
): AppAction[] => {
  const labels = new Map(groups.flatMap((g) => g.categories.map((c) => [c.id, c.label])));
  const names  = new Map(groups.map((g) => [g.id, g.name]));

  return [
    ...classifications.map((c): AppAction => ({
      cmd:  'modelAction',
      data: { model: 'Categories', act: 'saveClassification', params: [{ ...c, model }] },
    })),
    ...members.map((m): AppAction => ({
      cmd:  'log',
      data: [`${ m.name } (${ m.id })\n`
        + classifications.filter((c) => c.memberId === m.id)
          .map((c) => `    ${ names.get(c.groupId) }: `
            + (c.categoryIds.length > 0 ? c.categoryIds.map((id) => labels.get(id)).join(', ') : '-')
            + (c.notes.length > 0 ? ` (${ c.notes })` : ''))
          .join('\n')],
    })),
    ...(missing.length > 0
      ? [{
        cmd:  'log',
        data: ['no answer, left for the next run: '
          + missing.map((m) => `${ m.memberId } ${ m.group }`).join('; ')],
      } as AppAction]
      : []),
  ];
};
