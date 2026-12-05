// The works the home page features: Scripture, and the authors whose works
// the library's other books cite most (see GET /books/most-cited). Ids are the
// books' (books.id) and the authors' (authors.id).
import { workPath } from './works';

export type FeaturedLink = { label: string, href: string };

export type FeaturedWork = {
  key: string,
  // what it is, above its name
  kind: string,
  name: string,
  // its works, to go straight to
  works: FeaturedLink[],
  // all of them, and other ways in
  more: FeaturedLink[],
};

// a work's own page (see core/works.ts)
const book = workPath;

export const FEATURED_WORKS: FeaturedWork[] = [
  {
    key:         'scripture',
    kind:        'Holy Scripture',
    name:        'The Vulgate and the Douay-Rheims',
    works:       [{ label: 'The Holy Bible: Douay-Rheims', href: book('douay-rheims') }],
    more:        [],
  },
  {
    key:         'augustine',
    kind:        'Doctor of the Church',
    name:        'Augustine of Hippo',
    works:       [
      { label: 'City of God', href: book('npnf102-city-of-god') },
      { label: 'Confessions', href: book('npnf101-the-confessions') },
      { label: 'On the Holy Trinity', href: book('npnf103-on-the-holy-trinity') },
      { label: 'Enchiridion', href: book('npnf103-the-enchiridion') },
    ],
    more:        [
      { label: 'All works in English', href: '/authors/29' },
      { label: 'In Latin', href: '/authors/3968' },
    ],
  },
  {
    key:         'aquinas',
    kind:        'Doctor of the Church',
    name:        'Thomas Aquinas',
    works:       [
      { label: 'Summa Theologiae', href: book('summa-theologiae') },
      { label: 'Summa Contra Gentiles', href: book('summa-contra-gentiles-pegis') },
      { label: 'Commentary on the Sentences', href: book('aquinas-commentary-on-the-sentences') },
      { label: 'De Veritate', href: book('aquinas-de-veritate') },
    ],
    more:        [{ label: 'All works', href: '/authors/119' }],
  },
  {
    key:         'aristotle',
    kind:        'The Philosopher',
    name:        'Aristotle',
    works:       [
      { label: 'Metaphysics', href: book('aristotle-metaphysics') },
      { label: 'Nicomachean Ethics', href: book('aristotle-nicomachean-ethics') },
      { label: 'Physics', href: book('aristotle-physics') },
      { label: 'On the Soul', href: book('aristotle-on-the-soul') },
    ],
    more:        [{ label: 'All works', href: '/authors/56' }],
  },
];
