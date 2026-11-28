// The category groups and categories the collection starts with (see
// migrations/0038_create_categories.ts), added by the seed-categories command.
// Their descriptions are what the LLM sorting things into them is told (see
// core/category_classification.ts), so they say where the lines fall.
import type { CategoryMemberKind } from '../api/database.ts';

export type CategoryDef = { name: string, description?: string, children?: CategoryDef[] };

export type CategoryGroupDef = {
  name: string,
  description: string,
  appliesTo: CategoryMemberKind[],
  many: boolean,
  categories: CategoryDef[],
};

const named = (...names: string[]): CategoryDef[] => names.map((name) => ({ name }));

export const DEFAULT_CATEGORY_GROUPS: CategoryGroupDef[] = [
  {
    name:        'Religious affiliation',
    description: 'The religion or church the author belonged to when writing (for a convert, the one '
      + 'of their best-known works), or that a book or journal is written from.',
    appliesTo:   ['author', 'book', 'journal'],
    many:        false,
    categories:  [
      { name: 'Catholic', description: 'Roman or Eastern Catholic' },
      { name: 'Eastern Orthodox' },
      { name: 'Oriental Orthodox' },
      { name: 'Lutheran' },
      { name: 'Reformed', description: 'Calvinist, Presbyterian, Puritan' },
      { name: 'Anglican' },
      { name: 'Other Protestant', description: 'Methodist, Baptist, Anabaptist and the like' },
      { name: 'Early Church', description: 'Christian, before the split of East and West (1054)' },
      { name: 'Jewish' },
      { name: 'Muslim' },
      { name: 'Classical pagan', description: 'Greek and Roman, before Christianity' },
      { name: 'Secular', description: 'Writing from no religion, or against religion' },
    ],
  },
  {
    name:        'Religious order',
    description: 'The religious order or congregation the author belonged to, or that publishes '
      + 'the journal. Leave it empty for laymen and diocesan clergy unless sure.',
    appliesTo:   ['author', 'journal'],
    many:        false,
    categories:  [
      ...named('Dominican', 'Franciscan', 'Capuchin', 'Jesuit', 'Benedictine', 'Cistercian',
        'Carmelite', 'Augustinian', 'Redemptorist', 'Oratorian', 'Passionist', 'Marist',
        'Basilian'),
      { name: 'Diocesan clergy', description: 'A secular priest or bishop, in no order' },
      { name: 'Laity', description: 'Neither cleric nor religious' },
      { name: 'Other order' },
    ],
  },
  {
    name:        'School of thought',
    description: 'The philosophical or theological schools the author or work belongs to or is '
      + 'chiefly of. Only those it plainly belongs to, not every one it discusses.',
    appliesTo:   ['author', 'book', 'journal'],
    many:        true,
    categories:  [
      { name: 'Thomism', description: 'Following Thomas Aquinas, in any period' },
      { name: 'Neo-Scholasticism', description: 'The 19th- and 20th-century scholastic revival' },
      { name: 'Transcendental Thomism', description: 'Maréchal, Rahner, Lonergan and followers' },
      { name: 'Scotism', description: 'Following John Duns Scotus' },
      { name: 'Augustinianism', description: 'Following Augustine, as Bonaventure and his school' },
      { name: 'Nominalism', description: 'Ockham and the via moderna' },
      { name: 'Suarezianism', description: 'Following Francisco Suárez' },
      { name: 'Aristotelianism', description: 'Aristotle and his commentators, Greek and Arabic' },
      { name: 'Platonism', description: 'Plato, the Neoplatonists and Christian Platonists' },
      { name: 'Stoicism' },
      { name: 'Mysticism', description: 'Mystical and ascetical theology as a tradition' },
      { name: 'Humanism', description: 'Renaissance humanism' },
      { name: 'Rationalism', description: 'Descartes, Spinoza, Leibniz, Wolff' },
      { name: 'Empiricism', description: 'Locke, Berkeley, Hume' },
      { name: 'Kantianism' },
      { name: 'Idealism', description: 'German and British idealism, Hegel and after' },
      { name: 'Phenomenology', description: 'Husserl, Stein, Scheler, Heidegger' },
      { name: 'Personalism', description: 'Mounier, Maritain\'s personalism, Wojtyła' },
      { name: 'Existentialism' },
      { name: 'Analytic philosophy' },
      { name: 'Pragmatism' },
      { name: 'Positivism', description: 'Comte, logical positivism' },
      { name: 'Modernism', description: 'Catholic Modernism: Loisy, Tyrrell' },
      { name: 'Ressourcement', description: 'The nouvelle théologie: de Lubac, Daniélou, Congar' },
    ],
  },
  {
    name:        'Era',
    description: 'When the author lived and wrote, or when the work was written (not when this '
      + 'edition or translation was printed).',
    appliesTo:   ['author', 'book'],
    many:        false,
    categories:  [
      { name: 'Ancient', description: 'Before Christ, and pagan antiquity after' },
      { name: 'Patristic', description: 'The Church Fathers, to about 750' },
      { name: 'Early medieval', description: 'About 750 to 1150' },
      { name: 'High Scholastic', description: 'About 1150 to 1350' },
      { name: 'Late medieval', description: 'About 1350 to 1500' },
      { name: 'Reformation and Second Scholastic', description: 'About 1500 to 1650' },
      { name: 'Early modern', description: 'About 1650 to 1800' },
      { name: '19th century', description: '1800 to 1900' },
      { name: 'Early 20th century', description: '1900 to 1962, before the Second Vatican Council' },
      { name: 'Late 20th century', description: '1962 to 2000' },
      { name: 'Contemporary', description: 'Since 2000' },
    ],
  },
  {
    name:        'Nationality',
    description: 'Where the author was from or mainly worked, as a country of today, or a region '
      + 'for those before nations (Latin West for most medieval authors without a clear one).',
    appliesTo:   ['author'],
    many:        false,
    categories:  [
      ...named('Italian', 'French', 'Spanish', 'Portuguese', 'German', 'Austrian', 'Belgian', 'Dutch',
        'Swiss', 'English', 'Scottish', 'Irish', 'Polish', 'Czech', 'Hungarian', 'Russian', 'Greek',
        'American', 'Canadian', 'Latin American', 'Australian'),
      { name: 'North African', description: 'Augustine, Tertullian, Cyprian' },
      { name: 'Near Eastern', description: 'Syria, Palestine, Egypt, Asia Minor, Persia' },
      { name: 'Byzantine' },
      { name: 'Latin West', description: 'A Western medieval author of no clear nation' },
      { name: 'Other nationality' },
    ],
  },
  {
    name:        'Language',
    description: 'The languages the text is in, as the reader has it here (a translation is in '
      + 'the language translated into; a facing-page edition in both).',
    appliesTo:   ['book', 'journal'],
    many:        true,
    categories:  named('Latin', 'Greek', 'Hebrew', 'English', 'French', 'German', 'Italian',
      'Spanish', 'Portuguese', 'Dutch', 'Polish', 'Other language'),
  },
  {
    name:        'Ecclesiastical standing',
    description: 'Titles the Church has given the author. Only those certainly held.',
    appliesTo:   ['author'],
    many:        true,
    categories:  [
      { name: 'Church Father' },
      { name: 'Doctor of the Church' },
      { name: 'Saint', description: 'Canonized' },
      { name: 'Blessed', description: 'Beatified, not yet canonized' },
      { name: 'Pope' },
      { name: 'Cardinal' },
      { name: 'Bishop', description: 'Including archbishops and patriarchs, not popes' },
    ],
  },
  {
    name:        'Subject',
    description: 'What the work is about, or what the author or journal mainly writes on: the '
      + 'narrowest categories that fit, a few at most.',
    appliesTo:   ['author', 'book', 'journal'],
    many:        true,
    categories:  [
      {
        name:     'Philosophy',
        children: named('Metaphysics', 'Epistemology', 'Logic', 'Natural philosophy',
          'Philosophy of mind', 'Ethics', 'Political philosophy', 'Aesthetics',
          'Philosophy of religion', 'History of philosophy'),
      },
      {
        name:     'Theology',
        children: [
          ...named('Dogmatic theology', 'Moral theology', 'Spiritual theology', 'Apologetics',
            'Sacramental theology', 'Liturgy', 'Mariology', 'Ecclesiology', 'Christology'),
          { name: 'Devotional', description: 'Prayers, meditations, lives of the saints' },
        ],
      },
      {
        name:     'Scripture',
        children: named('Old Testament', 'New Testament', 'Exegesis'),
      },
      { name: 'Canon law' },
      { name: 'Church history' },
      { name: 'History', description: 'Secular history' },
      { name: 'Natural science', description: 'Mathematics, astronomy, physics, medicine' },
      { name: 'Literature', description: 'Poetry, drama, letters as literature' },
      { name: 'Education' },
      { name: 'Social teaching', description: 'Economics and society from Catholic teaching' },
    ],
  },
  {
    name:        'Genre',
    description: 'The form of the work: the one that fits it best.',
    appliesTo:   ['book'],
    many:        false,
    categories:  [
      { name: 'Commentary', description: 'On a text: Scripture, Aristotle, the Sentences' },
      { name: 'Summa', description: 'A systematic whole of theology or philosophy' },
      { name: 'Disputed questions', description: 'Quaestiones disputatae, quodlibets' },
      { name: 'Treatise', description: 'A work on one subject, an opusculum' },
      { name: 'Textbook', description: 'A manual or course for students' },
      { name: 'Sermons' },
      { name: 'Letters' },
      { name: 'Catechism' },
      { name: 'Reference', description: 'A dictionary, encyclopedia, concordance, index' },
      { name: 'Church document', description: 'Councils, encyclicals, decrees, creeds' },
      { name: 'Biography' },
      { name: 'Journal article' },
      { name: 'Collected works', description: 'Several works of one author together' },
      { name: 'Anthology', description: 'Works of several authors together' },
      { name: 'Other genre' },
    ],
  },
  {
    name:        'Audience',
    description: 'Who the work or journal is written for.',
    appliesTo:   ['book', 'journal'],
    many:        false,
    categories:  [
      { name: 'Scholarly', description: 'For scholars and specialists' },
      { name: 'Students', description: 'For seminaries and universities' },
      { name: 'General readers', description: 'Popular works for educated readers' },
      { name: 'Devotional readers', description: 'For prayer and the spiritual life' },
      { name: 'Clergy', description: 'For priests in their ministry: preaching, confession' },
    ],
  },
];
