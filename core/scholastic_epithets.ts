// The authors the scholastics cite by an epithet rather than a name: the
// Master (of the Sentences) is Peter Lombard, the Philosopher Aristotle, the
// Commentator Averroes, the Apostle St. Paul, in his epistles. A citation
// giving one is given the author's name instead (and the Master's the
// Sentences as its title when it names none; the Apostle's is a citation of
// the Bible, of the epistle it names). Pure functions;
// core/citation_authors.ts applies them with the other authors it fills in.
import { bookName } from './bible.ts';
import { titleBook } from './extracted_bible_citations.ts';

export const LOMBARD_AUTHOR = 'Peter Lombard';
export const ARISTOTLE_AUTHOR = 'Aristotle';
export const AVERROES_AUTHOR = 'Averroes';

// "Magister", "Magistri", "Master", "the Master", "Mag.", "Magister
// Sententiarum"; not a master named ("Master Albert", "Magistri Henrici")
const MASTER = /^(?:the\s+)?(?:magist(?:er|ri)|master|mag\.?)(?:\s+sententiarum)?\.?$/i;

// The titles a citation of the Master gives for the Sentences: none, "Sent.",
// "Liber Sententiarum", "textus" (his text, as a commentary prints it)
const SENTENCES_TITLE = /^(?:|(?:in\s+)?(?:liber\s+|lib\.?\s+)?(?:[1-4]|i{1,3}|iv)?\.?\s*sent\w*\.?|liber|magistri|text(?:us)?\.?|lit(?:tera)?\.?)$/i;

const PHILOSOPHER = /^(?:the\s+)?philosoph(?:er|us|i)\.?$/i;

const COMMENTATOR = /^(?:the\s+)?comment(?:ator|\.)?$/i;

// "the Apostle", "Apostolus", "Apost.", "Apostle Paul"
const APOSTLE = /^(?:the\s+)?(?:apostle|apostolus|apostoli|apost\.?)(?:\s+paul)?$/i;

// The author (and title) an epithet names: a citation of the Master, the
// Philosopher, the Commentator or the Apostle with its author's name, the
// Master's citing the Sentences, the Apostle's the Bible (the epistle as its
// title, when it names a book of it); undefined for any other, or a work of
// the Master's that isn't the Sentences
export const epithetAuthor = (
  c: { author: string, title: string },
): { author: string, title: string } | undefined => {
  const author = c.author.trim();
  const title  = c.title.trim();
  const book   = titleBook(title);

  if (MASTER.test(author) && SENTENCES_TITLE.test(title)) {
    return { author: LOMBARD_AUTHOR, title: /sent/i.test(title) ? title : 'Sentences' };
  }
  else if (PHILOSOPHER.test(author)) {
    return { author: ARISTOTLE_AUTHOR, title };
  }
  else if (COMMENTATOR.test(author)) {
    return { author: AVERROES_AUTHOR, title };
  }
  else if (APOSTLE.test(author) && (book !== null || /^(?:|bible|epistles?)$/i.test(title))) {
    return { author: 'Bible', title: book === null ? '' : bookName(book) };
  }
  else {
    return undefined;
  }
};
