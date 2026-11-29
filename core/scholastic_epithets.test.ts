import { describe, expect, it } from '@jest/globals';
import { epithetAuthor } from './scholastic_epithets.ts';
import { fillCitationAuthors } from './citation_authors.ts';

describe('epithetAuthor', () => {
  it('names the Master Peter Lombard, his work the Sentences', () => {
    expect(epithetAuthor({ author: 'Magistri', title: '' })).toEqual({ author: 'Peter Lombard', title: 'Sentences' });
    expect(epithetAuthor({ author: 'the Master', title: 'Sent.' })).toEqual({ author: 'Peter Lombard', title: 'Sent.' });
    expect(epithetAuthor({ author: 'Master Albert', title: '' })).toBeUndefined();
    expect(epithetAuthor({ author: 'Master', title: 'Aurea Quodlibeta' })).toBeUndefined();
  });

  it('names the Philosopher Aristotle and the Commentator Averroes', () => {
    expect(epithetAuthor({ author: 'Philosophus', title: 'Phys.' })).toEqual({ author: 'Aristotle', title: 'Phys.' });
    expect(epithetAuthor({ author: 'the Commentator', title: 'Metaph.' })).toEqual({ author: 'Averroes', title: 'Metaph.' });
    expect(epithetAuthor({ author: 'Comment. on Ep. to Galat.', title: '' })).toBeUndefined();
  });

  it('takes the Apostle for the Bible, in the epistle named', () => {
    expect(epithetAuthor({ author: 'Apostle', title: '1 Cor' })).toEqual({ author: 'Bible', title: '1 Corinthians' });
    expect(epithetAuthor({ author: 'the Apostle', title: '' })).toEqual({ author: 'Bible', title: '' });
    expect(epithetAuthor({ author: 'Apostle', title: 'Apostolic Constitutions' })).toBeUndefined();
  });
});

describe('fillCitationAuthors, epithets', () => {
  it('gives the authors named by an epithet their names', () => {
    const [c] = fillCitationAuthors([{ author: 'Magister', title: '', location: 'd. 3' }]);
    expect(c).toEqual({ author: 'Peter Lombard', title: 'Sentences', location: 'd. 3' });
  });
});
