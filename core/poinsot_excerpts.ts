// The citations inline in John Poinsot's (John of St. Thomas's) Cursus
// Theologicus and Cursus Philosophicus (see core/poinsot_works.ts), read as
// Liguori's are (see core/inline_citations.ts): Vivès's edition prints them
// in plain text ("D. Thomas in 1 p., q. 25, art. 2", "Scotus in 1, dist.
// 2, q. 2", "Vasquez disp. 102, cap. 3", "Aristoteles lib. VII Metaph.,
// text. 15"), a run of locators after an author's name; his references to
// his own work ("ut diximus disp. 5, art. 2", "infra q. 4") aren't sent.
// Pure functions.
import { abbreviationList, type CitationProfile } from './inline_citations.ts';

// A locator: "q. 25", "art. 2", "dist. 2", "disp. 102", "lib. VII", "cap.
// 3", "lect. 3", "n. 12", "text. 15", "opusc. 3", "sect. 4", "1 p."
const LOCATOR = /\b(?:q|qu|quæst|quaest|art|ar|a|dist|d|disp|lib|l|c|cap|lect|n|num|sect|opusc|tract|tr|text|ad|quodl|quodlib|cont|contr|p)\.\s*(?:\d{1,4}|[IVXLC]{1,7})\b|\b\d\s*p\.\s*,/gi;

// Locators this near each other are one citation's
const RUN_GAP = 12;

// A name just before a run: a capitalized word not beginning a sentence's
// common words ("Sed", "Et", "Ad")
const NAME = /\b(?:D\.|S\.|B\.)?\s*([A-Z][a-zæœ]{2,})\b[^.;:]{0,30}$/;
const NOT_NAMES = new Set(['Sed', 'Et', 'Ad', 'In', 'Ex', 'Ut', 'Unde', 'Quod', 'Item', 'Atque', 'Nam', 'Ergo', 'Hic', 'Ubi', 'Cum', 'Si', 'Nec', 'Vel', 'Tum', 'Hoc', 'Deinde', 'Denique', 'Rursus', 'Probatur', 'Respondetur', 'Dico', 'Patet', 'Quia', 'Qui', 'Quæ', 'Dicendum', 'Contra', 'Confirmatur', 'Igitur', 'Ita', 'Dicitur']);

// His references to his own work: "ut diximus", "supra", "infra", "vide
// dicta"
const OWN = /\b(?:supra|infra|diximus|dicemus|dictum|dicta|dicetur|dicendum|vidimus|ostendimus|ostensum|probavimus|explicuimus|explicabimus|tractavimus|tractabimus|praecedenti|præcedenti|sequenti)\b[^.;]{0,25}$/i;

// The authorities he cites most, as he names them
export const ABBREVIATIONS: [string, string][] = [
  ['D. Thomas, S. Thomas, D. Thom., S. Doctor', 'Thomas Aquinas (Summa Theologiae: "1 p., q. 25, art. 2" is I, q. 25, a. 2; "1. 2." or "1-2" I-II; "2. 2." II-II; "3 p." III; "hic" the article commented; also In Sententias, Contra Gentes, De Veritate, De Potentia, Quodlibeta, Opuscula)'],
  ['Cajet., Cajetanus', 'Cajetan (Thomas de Vio), commentary on the Summa ("Cajetanus hic": on the article commented)'],
  ['Ferrar., Ferrariensis', 'Francesco Silvestri of Ferrara, commentary on the Contra Gentiles'],
  ['Capreol., Capreolus', 'John Capreolus, Defensiones theologiae (on the Sentences, "in 1, dist. 2, q. 1")'],
  ['Scot., Scotus', 'John Duns Scotus (on the Sentences, "in 1, dist. 2, q. 2"; Quodlibeta)'],
  ['Durand., Durandus', 'Durandus of Saint-Pourçain (on the Sentences)'], ['Gabr., Gabriel', 'Gabriel Biel (on the Sentences)'],
  ['Ockam, Occam', 'William of Ockham'], ['Aureol., Aureolus', 'Peter Auriol'], ['Henric., Henricus', 'Henry of Ghent (Quodlibeta)'],
  ['Vasq., Vasquez', 'Gabriel Vázquez (commentary on the Summa, by disputation: "1 p., disp. 102, cap. 3")'],
  ['Suar., Suarez', 'Francisco Suárez (Disputationes Metaphysicae; De Deo; De Gratia; De Legibus...)'],
  ['Molin., Molina', 'Luis de Molina (Concordia; commentary on the Summa)'], ['Bañez, Bannez', 'Domingo Báñez (commentary on the Summa)'],
  ['Medin., Medina', 'Bartolomé de Medina (commentary on the Summa)'], ['Valent., Valentia', 'Gregorio de Valencia, Commentarii theologici'],
  ['Zumel', 'Francisco Zumel'], ['Alvarez', 'Diego Álvarez'], ['Lemos', 'Tomás de Lemos'], ['Soto, Sotus', 'Domingo de Soto'],
  ['Victoria', 'Francisco de Vitoria'], ['Javell., Javellus', 'Chrysostom Javelli'], ['Conrad., Conradus', 'Conrad Koellin'],
  ['Fonseca', 'Pedro da Fonseca (on Aristotle\'s Metaphysics)'], ['Hurtad., Hurtado', 'Pedro Hurtado de Mendoza'],
  ['Arriaga', 'Rodrigo de Arriaga'], ['Granad., Granado', 'Diego Granado'], ['Lorca', 'Pedro de Lorca'],
  ['Curiel', 'Juan Alfonso Curiel'], ['Ripalda', 'Juan Martínez de Ripalda'], ['Lugo', 'Juan de Lugo'],
  ['Conimbr., Complut.', 'the Coimbra (Conimbricenses) and Alcalá (Complutenses) commentators on Aristotle'],
  ['Arist., Aristoteles, Philosophus', 'Aristotle ("lib. VII Metaph., text. 15": Metaphysics, book VII, text 15; Physic., De Anima, Posterior., Ethic.)'],
  ['Aug., August., Augustinus', 'Augustine of Hippo'], ['Dionys., Dionysius', 'Pseudo-Dionysius the Areopagite'],
  ['Magist., Magister', 'Peter Lombard, Sentences ("Magister in 1, dist. 17")'],
  ['Trid., Concil. Trid.', 'Council of Trent ("sess. 6, cap. 16", "can. 32")'],
];

const PROMPT = `You read the citations in excerpts of John Poinsot's (John of St. Thomas's) Cursus Theologicus and Cursus Philosophicus: scholastic Latin of the 17th century, in Vivès's edition (Paris, 1883-1886), OCR'd. The excerpts are in reading order.

For each excerpt, list every work it cites with a place or a title: an author's work ("Scotus in 1, dist. 2, q. 2", "Vasquez disp. 102, cap. 3", "Suarez lib. 3 de Deo, cap. 4"), Aquinas ("D. Thomas in 1 p., q. 25, art. 2", "1. 2., q. 109, art. 2", "q. 22 de Verit., art. 5", "opusc. 3"), Aristotle ("lib. VII Metaph., text. 15"), Scripture ("Joan. XVII", "Rom. 8"), a council, a Father.

Leave out:
- Poinsot's references to his own work, with no other author named: "ut diximus disp. 5, art. 2", "supra art. 2", "infra q. 4", "vide dicta in quæst. 12", "praecedenti disputatione";
- an author named in the argument with no work or place ("ut Vasquez dicit", "contra Suarez"): not a citation; but "Cajetanus hic", "Ferrariensis hic" are his commentary on the article or chapter at hand: cite it with an empty location;
- "ibid.", "loc. cit." or "supra cit." when the work it refers to isn't in this excerpt or the one before; when it is, cite that work again with this place.

For each citation:
- author: the author's name in full, as usually given in English ("John Duns Scotus", "Thomas Aquinas", "Francisco Suárez"); for Scripture "Bible"; for a council its name ("Council of Trent").
- title: the work's title in full where you know it ("Summa Theologiae", "Ordinatio", "Disputationes Metaphysicae", "Quaestiones disputatae de veritate", "Metaphysics"); for Scripture the book's name ("John"); for a commentary on the Summa or the Sentences, "Commentary on the Summa Theologiae" or "Commentary on the Sentences".
- collection, issue: null.
- location: the place as cited ("in 1, dist. 2, q. 2"); for Aquinas's Summa Theologiae, in the standard form instead: "I, q. 25, a. 2", "I-II, q. 109, a. 2", "II-II, q. 1, a. 4", "III, q. 2, a. 1"; for a commentary on the Summa, the place in the Summa commented, in the same form, with the commentator's own division after it ("I, q. 25, disp. 102, c. 3").
- raw: the citation's own text, exactly as in the excerpt.
- locationsCited: its parts, in order: lib./l. a book, dist. a distinction, q. a question, art./a. an article, disp. a disputation, sect. a part, c./cap. a chapter, lect. a lecture, n./num. a position, text. a position, tract. a treatise, ad an ad, a verse of Scripture a verse. For Aquinas's Summa: the part as a part (I = 1, I-II = 2, II-II = 3, III = 4), then question and article.

The authorities he cites most, as he names them:
${ abbreviationList(ABBREVIATIONS) }

Answer with every excerpt's id, in order, and its citations ([] for none).`;

// The runs of locators in a paragraph, each with where it begins and ends
const runs = (plain: string): [number, number, number][] => (
  [...plain.matchAll(LOCATOR)].reduce<[number, number, number][]>((all, m) => {
    const last = all.at(-1);
    return last !== undefined && m.index! - last[1] <= RUN_GAP
      ? [...all.slice(0, -1), [last[0], m.index! + m[0].length, last[2] + 1]]
      : [...all, [m.index!, m.index! + m[0].length, 1]];
  }, [])
);

// Poinsot's citations: a run of locators after an author's name, or of two
// or more; not one after "ut diximus", "supra"...
export const POINSOT_PROFILE: CitationProfile = {
  spans: (text) => {
    // (italics too: the tags as spaces, its places where they were)
    const words = text.replace(/<\/?i>/g, (m) => ' '.repeat(m.length));
    return runs(words).flatMap(([start, end, count]) => {
      const before = words.slice(Math.max(0, start - 40), start);
      const name   = NAME.exec(before);
      const named  = name !== null && !NOT_NAMES.has(name[1]!);
      return OWN.test(before) && !named
        ? []
        : named || count >= 2 ? [[start, end] as const] : [];
    });
  },
  prompt:        PROMPT,
  abbreviations: ABBREVIATIONS,
};
