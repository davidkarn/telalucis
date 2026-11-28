import { describe, expect, it } from '@jest/globals';
import {
  categoryLabels, classificationActions, classificationFormat, classifiedResults,
  type GroupToClassify, type MemberToClassify,
} from './category_classification.ts';
import { DEFAULT_CATEGORY_GROUPS } from './default_categories.ts';

const era: GroupToClassify = {
  id: '1', name: 'Era', description: '', many: false,
  categories: [
    { id: '10', label: 'Patristic', description: '' },
    { id: '11', label: 'High Scholastic', description: '' },
  ],
};

const subject: GroupToClassify = {
  id: '2', name: 'Subject', description: '', many: true,
  categories: [
    { id: '20', label: 'Philosophy', description: '' },
    { id: '21', label: 'Philosophy / Metaphysics', description: '' },
    { id: '22', label: 'Theology', description: '' },
  ],
};

const members: MemberToClassify[] = [
  { id: '7', name: 'Bonaventure', details: {} },
  { id: '8', name: 'Augustine', details: {} },
];

describe('categoryLabels', () => {
  it('names each category after those it is under', () => {
    const labels = categoryLabels([
      { id: '1', name: 'Philosophy', parent_id: null },
      { id: '2', name: 'Metaphysics', parent_id: '1' },
      { id: '3', name: 'Ontology', parent_id: '2' },
    ]);

    expect([...labels.values()]).toEqual([
      'Philosophy', 'Philosophy / Metaphysics', 'Philosophy / Metaphysics / Ontology',
    ]);
  });

  it('stops at a loop rather than going round it', () => {
    const labels = categoryLabels([
      { id: '1', name: 'A', parent_id: '2' },
      { id: '2', name: 'B', parent_id: '1' },
    ]);

    expect(labels.get('1')).toBe('B / A');
  });
});

describe('classifiedResults', () => {
  it('reads the categories chosen, ignoring case, and keeps the notes', () => {
    const { classifications, missing } = classifiedResults('author', members, [era, subject], {
      results: [
        { id: '7', groups: [
          { group: 'era', categories: ['high scholastic'], notes: ' died 1274 ' },
          { group: 'Subject', categories: ['Theology', 'Philosophy'], notes: '' },
        ] },
        { id: '8', groups: [
          { group: 'Era', categories: ['Patristic'], notes: '' },
          { group: 'Subject', categories: [], notes: 'unsure' },
        ] },
      ],
    });

    expect(classifications).toEqual([
      { kind: 'author', memberId: '7', groupId: '1', categoryIds: ['11'], notes: 'died 1274' },
      { kind: 'author', memberId: '7', groupId: '2', categoryIds: ['22', '20'], notes: '' },
      { kind: 'author', memberId: '8', groupId: '1', categoryIds: ['10'], notes: '' },
      { kind: 'author', memberId: '8', groupId: '2', categoryIds: [], notes: 'unsure' },
    ]);
    expect(missing).toEqual([]);
  });

  it('keeps one category in a group of one, and drops a parent chosen with its child', () => {
    const { classifications } = classifiedResults('book', members.slice(0, 1), [era, subject], {
      results: [{ id: '7', groups: [
        { group: 'Era', categories: ['Patristic', 'High Scholastic'], notes: '' },
        { group: 'Subject', categories: ['Philosophy', 'Philosophy / Metaphysics'], notes: '' },
      ] }],
    });

    expect(classifications.map((c) => c.categoryIds)).toEqual([['10'], ['21']]);
  });

  it('drops categories of other groups, unknown members and groups, and repeats', () => {
    const { classifications, missing } = classifiedResults('author', members, [era], {
      results: [
        { id: '7', groups: [
          { group: 'Era', categories: ['Theology', 'Made up', 'Patristic', 'Patristic'], notes: '' },
          { group: 'Era', categories: ['High Scholastic'], notes: 'second answer' },
          { group: 'Genre', categories: [], notes: '' },
        ] },
        { id: '99', groups: [{ group: 'Era', categories: ['Patristic'], notes: '' }] },
      ],
    });

    expect(classifications).toEqual([
      { kind: 'author', memberId: '7', groupId: '1', categoryIds: ['10'], notes: '' },
    ]);
    expect(missing).toEqual([{ memberId: '8', group: 'Era' }]);
  });

  it('takes an answer that is not what was asked for as no answer', () => {
    for (const answer of [null, 'text', { results: 'none' }, { results: [{ id: '7', groups: 3 }] }]) {
      const { classifications, missing } = classifiedResults('author', members, [era], answer);

      expect(classifications).toEqual([]);
      expect(missing).toHaveLength(2);
    }
  });
});

describe('classificationFormat', () => {
  it('limits the answer to the groups and their labels', () => {
    const schema = JSON.stringify(classificationFormat([era, subject]).json_schema.schema);

    expect(schema).toContain('["Era","Subject"]');
    expect(schema).toContain('"Philosophy / Metaphysics"');
  });
});

describe('classificationActions', () => {
  it('saves each classification with its model, and logs what was chosen', () => {
    const actions = classificationActions(members.slice(0, 1), [era], [
      { kind: 'author', memberId: '7', groupId: '1', categoryIds: ['11'], notes: 'died 1274' },
    ], [], 'm');

    expect(actions[0]).toEqual({
      cmd:  'modelAction',
      data: {
        model:  'Categories',
        act:    'saveClassification',
        params: [{
          kind: 'author', memberId: '7', groupId: '1', categoryIds: ['11'], notes: 'died 1274', model: 'm',
        }],
      },
    });
    expect(actions[1]).toEqual({
      cmd: 'log', data: ['Bonaventure (7)\n    Era: High Scholastic (died 1274)'],
    });
  });
});

describe('DEFAULT_CATEGORY_GROUPS', () => {
  it('names each category once among those beside it', () => {
    const repeated = (names: string[]) => names.filter((n, i) => names.indexOf(n.toLowerCase()) !== i);
    const check    = (categories: { name: string, children?: { name: string }[] }[]): string[] => [
      ...repeated(categories.map((c) => c.name.toLowerCase())),
      ...categories.flatMap((c) => check(c.children ?? [])),
    ];

    expect(DEFAULT_CATEGORY_GROUPS.flatMap((g) => check(g.categories))).toEqual([]);
    expect(repeated(DEFAULT_CATEGORY_GROUPS.map((g) => g.name.toLowerCase()))).toEqual([]);
  });
});
