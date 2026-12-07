// The citations inline in Francisco Suárez's works (see core/suarez_works.ts),
// read as Poinsot's are (see core/poinsot_excerpts.ts and
// core/inline_citations.ts): Vivès's edition prints them in plain text, a
// run of locators after an author's name ("D. Thomas, 1. 2, quæst. 49, art.
// 4", "Scotus, in 1, dist. 37", "Alens., 4 part., quæst. 53, membr. 4");
// besides, Scripture by book and chapter ("Exod. 44, Jud. 7, et 4 Reg.
// 41"), and canon and civil law by a canon's or a law's first words ("cap.
// Firmiter, de summa Trinit.", "l. Jura, ff de Legibus"). His references to
// his own work ("ut diximus disp. 5, sect. 2", "supra, cap. 3") aren't
// sent. Pure functions.
import { abbreviationList, type CitationProfile } from './inline_citations.ts';

// A locator: "q. 25", "quæst. 49", "art. 2", "dist. 2", "disp. 102", "lib.
// VII", "cap. 3", "lect. 3", "n. 12", "text. 15", "opusc. 3", "sect. 4",
// "membr. 4", "dub. 2", "sess. 6", "can. 3", "comm. 18", "1 p.", "4 part."
const LOCATOR = /\b(?:q|qu|quæst|quaest|quæstione|art|ar|a|dist|d|disp|lib|l|c|cap|lect|n|num|sect|opusc|tract|tr|text|ad|quodl|quodlib|cont|contr|p|part|membr|dub|sess|can|comm|serm|epist|ep|hom|tom|t|col|cent|verb)\.\s*(?:\d{1,4}|[IVXLC]{1,7})\b|\b\d\s*(?:p|part)\.\s*,/gi;

// Locators this near each other are one citation's
const RUN_GAP = 12;

// A name just before a run: a capitalized word not one of a sentence's
// common words ("Sed", "Et", "Ad")
const NAME      = /\b(?:D\.|S\.|B\.|P\.)?\s*([A-Z][a-zæœ]{2,})\b[^.;:]{0,30}$/;
const NOT_NAMES = new Set([
  'Sed', 'Et', 'Ad', 'In', 'Ex', 'Ut', 'Unde', 'Quod', 'Item', 'Atque', 'Nam', 'Ergo', 'Hic', 'Ubi', 'Cum',
  'Si', 'Nec', 'Vel', 'Tum', 'Hoc', 'Deinde', 'Denique', 'Rursus', 'Probatur', 'Respondetur', 'Dico',
  'Patet', 'Quia', 'Qui', 'Quæ', 'Dicendum', 'Contra', 'Confirmatur', 'Igitur', 'Ita', 'Dicitur',
  'Secundo', 'Tertio', 'Primo', 'Quarto', 'Ultimo', 'Præterea', 'Tandem', 'Itaque', 'Hinc', 'Idem',
  'Dices', 'Objicitur', 'Respondeo', 'Assertio', 'Conclusio', 'Ratio',
]);

// His references to his own work: "ut diximus", "supra", "infra", "dicta",
// "hac disputatione", "sectione præcedenti"
const OWN = /\b(?:supra|infra|diximus|dicemus|dictum|dicta|dicetur|dicendum|vidimus|ostendimus|ostensum|probavimus|explicuimus|explicabimus|tractavimus|tractabimus|tractatum|praecedenti|præcedenti|sequenti|hac|hoc|nostr\w*|inferius|superius)\b[^.;]{0,25}$/i;

// Scripture by its book's Latin abbreviation and a chapter ("Exod. 44",
// "4 Reg. 41", "Matth. 5, 28", "Psal. 118", "ad Rom. 8")
const SCRIPTURE = /\b(?:[1-4]\s*)?(?:Gen|Genes|Exod|Levit|Lev|Num|Deut|Jos|Josue|Jud|Judic|Ruth|Reg|Paral|Paralip|Esdr|Neh|Tob|Judith|Esth|Job|Psal|Psalm|Ps|Prov|Eccl|Eccles|Eccli|Cant|Sap|Isai|Isa|Jerem|Thren|Bar|Ezech|Dan|Ose|Joel|Amos|Abd|Jon|Mich|Nah|Habac|Soph|Agg|Zach|Malach|Mach|Matth|Marc|Luc|Joan|Act|Rom|Cor|Galat|Gal|Ephes|Philip|Philipp|Coloss|Col|Thess|Thessal|Tim|Tit|Philem|Hebr|Jac|Petr|Judæ|Apoc)\.?\s*\d{1,3}\b/g;

// Canon and civil law by a canon's or law's first words ("cap. Firmiter",
// "c. Omnis utriusque", "l. Jura, ff de Legibus", "§ Si quis")
const LAW = /\b(?:cap|c|l|leg)\.\s*[A-Z][a-z]{2,}(?:\s+[a-z]{2,}){0,2}(?:,?\s*(?:ff|C\.|de|in)\b[^;.]{0,30})?/g;

// The authorities he cites most, as he names them
export const ABBREVIATIONS: [string, string][] = [
  ['D. Thomas, S. Thomas, D. Thom., D. Th.', 'Thomas Aquinas (Summa Theologiae: "1 p., q. 25, art. 2" is I, q. 25, a. 2; "1. 2." or "1-2" I-II; "2. 2." II-II; "3 p." III; "hic" the article commented; also In Sententias ("in 4, dist. 9"), Contra Gentes, De Veritate, De Potentia, De Malo, Quodlibeta, Opuscula)'],
  ['Cajet., Cajetanus', 'Cajetan (Thomas de Vio): commentary on the Summa ("Cajetanus hic": on the article commented); Summula; Opuscula'],
  ['Ferrar., Ferrariensis', 'Francesco Silvestri of Ferrara, commentary on the Contra Gentiles'],
  ['Capreol., Capreolus', 'John Capreolus, Defensiones theologiae (on the Sentences)'],
  ['Scot., Scotus', 'John Duns Scotus (on the Sentences, "in 1, dist. 2, q. 2"; Quodlibeta; on the Metaphysics)'],
  ['Durand., Durandus', 'Durandus of Saint-Pourçain (on the Sentences)'], ['Gabr., Gabriel', 'Gabriel Biel (on the Sentences; on the Canon of the Mass, "lect. 51")'],
  ['Ocham, Occam', 'William of Ockham'], ['Aureol., Aureolus', 'Peter Auriol'], ['Henric., Henricus', 'Henry of Ghent (Quodlibeta; Summa)'],
  ['Alens., Alex. Alens., Alensis', 'Alexander of Hales, Summa ("2 part., q. 53, membr. 4, art. 3")'],
  ['Bonav., S. Bonavent.', 'Bonaventure (on the Sentences)'], ['Albert., Albertus', 'Albert the Great'],
  ['Ægid., Ægidius', 'Giles of Rome'], ['Richard., Ricardus', 'Richard of Middleton (on the Sentences)'],
  ['Gregor., Greg. Arimin., Ariminensis', 'Gregory of Rimini (on the Sentences); "Greg." alone with a work of a Father, Gregory the Great'],
  ['Palud., Paludanus', 'Peter de la Palud (on the Sentences)'], ['Argent., Argentina', 'Thomas of Strasbourg (on the Sentences)'],
  ['Marsil.', 'Marsilius of Inghen'], ['Major', 'John Mair (on the Sentences)'], ['Almain.', 'Jacques Almain'],
  ['Gerson', 'Jean Gerson'], ['Herv., Hervæus', 'Hervaeus Natalis'], ['Sonc., Soncin.', 'Paulus Soncinas, on the Metaphysics'],
  ['Javell., Javellus', 'Chrysostom Javelli'],
  ['Vasq., Vasquez', 'Gabriel Vázquez (commentary on the Summa, by disputation: "1 p., disp. 102, cap. 3")'],
  ['Molin., Molina', 'Luis de Molina (Concordia; commentary on the Summa; De Justitia et Jure)'],
  ['Bañez, Bannez', 'Domingo Báñez (commentary on the Summa)'], ['Medin., Medina', 'Bartolomé de Medina (commentary on the Summa)'],
  ['Valent., Valentia', 'Gregorio de Valencia, Commentarii theologici'], ['Soto, Sotus', 'Domingo de Soto (De Justitia et Jure; on the Sentences; De Natura et Gratia)'],
  ['Victor., Victoria', 'Francisco de Vitoria (Relectiones)'], ['Canus, Cano, Melch. Can.', 'Melchior Cano, De Locis Theologicis'],
  ['Bellarm., Bellarminus', 'Robert Bellarmine, Controversiae'], ['Toletus, Tolet.', 'Francisco de Toledo'],
  ['Fonseca', 'Pedro da Fonseca (on Aristotle\'s Metaphysics)'], ['Conimbr.', 'the Coimbra commentators on Aristotle'],
  ['Navarr., Navar.', 'Martín de Azpilcueta (Navarrus), Enchiridion (Manuale confessariorum); commentaries'],
  ['Sylv., Sylvest.', 'Sylvester Prierias, Summa Sylvestrina (by its entries: "verb. Votum, q. 3")'],
  ['Angel.', 'Angelus de Clavasio, Summa Angelica (by its entries: "verb. Missa, num. 57"); "Angel." with "verb." is always this'],
  ['Armill., Tabien., Rosell.', 'the Summae Armilla, Tabiena and Rosella (by their entries)'],
  ['Panorm., Abbas', 'Nicolaus de Tudeschis (Panormitanus), on the Decretals'], ['Hostiens., Host.', 'Hostiensis (Henry of Segusio), Summa aurea; on the Decretals'],
  ['Innoc.', 'Pope Innocent IV, on the Decretals'], ['Joan. Andr.', 'Johannes Andreae, on the Decretals'],
  ['Gloss., Glossa', 'the Glossa ordinaria (on Scripture, or on the canon or civil law cited with it)'],
  ['Bart., Bartol.', 'Bartolus of Saxoferrato'], ['Bald.', 'Baldus de Ubaldis'], ['Covarr., Covarruv.', 'Diego de Covarrubias'],
  ['Arist., Aristoteles, Philosophus', 'Aristotle ("lib. VII Metaph., text. 15": Metaphysics, book VII, text 15; Physic., De Anima, Posterior., Ethic., Polit.)'],
  ['Comment., Averr.', 'Averroes, the Commentator'], ['Avicen.', 'Avicenna'], ['Alexander Aphrodisæus', 'Alexander of Aphrodisias'],
  ['Aug., August., Augustinus', 'Augustine of Hippo ("lib. 3 de Trin., c. 4")'], ['Dionys., Dionysius', 'Pseudo-Dionysius the Areopagite'],
  ['Damasc., Damascenus', 'John of Damascus (De Fide Orthodoxa: "lib. 4 de Fide, cap. 44")'], ['Hieron., Hier.', 'Jerome'],
  ['Ambr.', 'Ambrose'], ['Chrysost.', 'John Chrysostom'], ['Basil.', 'Basil the Great'], ['Greg. Naz., Nazianz.', 'Gregory of Nazianzus'],
  ['Hilar.', 'Hilary of Poitiers'], ['Cyprian.', 'Cyprian'], ['Tertull.', 'Tertullian'], ['Anselm.', 'Anselm'], ['Bern., Bernard.', 'Bernard of Clairvaux'],
  ['Magist., Magister', 'Peter Lombard, Sentences ("Magister in 1, dist. 17")'],
  ['Trid., Concil. Trid., Tridentinum', 'Council of Trent ("sess. 6, cap. 16", "can. 32")'],
  ['Later., Lateran., Florent., Constant., Vienn.', 'the Lateran, Florentine, Constance and Vienne councils'],
  ['cap. ..., c. ..., de ..., in 6, Clement., Extrav., dist., caus.', 'canon law: the Decretals ("cap. Firmiter, de summa Trinit."), the Sext ("in 6"), the Clementines, the Extravagantes; Gratian\'s Decretum ("dist. 50", "caus. 23, q. 5")'],
  ['l. ..., ff, C.', 'civil law: the Digest ("l. Jura, ff de Legibus") and the Code ("C. de ...")'],
];

const PROMPT = `You read the citations in excerpts of Francisco Suárez's works (Opera Omnia, Vivès, Paris, 1856-1878): scholastic Latin of the 16th and 17th centuries, OCR'd. The excerpts are in reading order.

For each excerpt, list every work it cites with a place or a title: an author's work ("Scotus, in 1, dist. 37", "Vasquez, 1 p., disp. 102, cap. 3", "Molina, Concordia, q. 14, art. 13, disp. 50"), Aquinas ("D. Thomas, 1. 2, quæst. 49, art. 4", "q. 22 de Verit., art. 5", "opusc. 3"), Aristotle ("lib. VII Metaph., text. 15"), Scripture ("Exod. 44", "4 Reg. 41", "Matth. 5, 28"), a council ("Trid., sess. 6, cap. 16"), a Father, a summa of cases by its entry ("Angel., verb. Missa, num. 57"), canon law ("cap. Firmiter, de summa Trinit.") or civil law ("l. Jura, ff de Legibus").

Leave out:
- Suárez's references to his own work, with no other author named: "ut diximus disp. 5, sect. 2", "supra, cap. 3", "infra, lib. 4", "sect. præced.", "in tractatu de Gratia", "lib. 1 hujus operis";
- an author named in the argument with no work or place ("ut Vasquez dicit", "contra Durandum"): not a citation; but "Cajetanus hic", "Ferrariensis hic" are his commentary on the article or chapter at hand: cite it with an empty location;
- a number of the text's own paragraphs, a year, a sum of money;
- "ibid.", "loc. cit." or "supra cit." when the work it refers to isn't in this excerpt or the one before; when it is, cite that work again with this place.

For each citation:
- author: the author's name in full, as usually given in English ("John Duns Scotus", "Thomas Aquinas", "Alexander of Hales", "Martín de Azpilcueta"); for Scripture "Bible"; for a council its name ("Council of Trent"); for canon law "Corpus Juris Canonici", for civil law "Corpus Juris Civilis".
- title: the work's title in full where you know it ("Summa Theologiae", "Ordinatio", "Concordia", "De Locis Theologicis", "Metaphysics", "De Trinitate"); for Scripture the book's name ("Exodus", "4 Kings"); for a commentary on the Summa or the Sentences, "Commentary on the Summa Theologiae" or "Commentary on the Sentences"; for canon law "Decretales Gregorii IX", "Liber Sextus", "Clementinae", "Extravagantes" or "Decretum Gratiani", for civil law "Digesta" or "Codex"; else as cited.
- collection, issue: null.
- location: the place as cited ("in 1, dist. 37"); for Aquinas's Summa Theologiae, in the standard form instead: "I, q. 25, a. 2", "I-II, q. 49, a. 4", "II-II, q. 1, a. 4", "III, q. 2, a. 1"; for a commentary on the Summa, the place in the Summa commented, in the same form, with the commentator's own division after it ("I, q. 25, disp. 102, c. 3"); for canon and civil law, the canon or law by its first words and its title ("c. Firmiter, de summa Trinitate").
- raw: the citation's own text, exactly as in the excerpt.
- The OCR often reads a "1" as "4" in numbers: where a number can't be right, correct it in location and locationsCited (not in raw): "Trid., sess. 43" is session 13 (Trent had 25), "Luc. 44" is Luke 11 (Luke has 24 chapters), "epist. 450" of Jerome is letter 150.
- locationsCited: its parts, in order: lib./l. a book, dist. a distinction, q./quæst. a question, art./a. an article, disp. a disputation, sect. a part, c./cap. a chapter, lect. a lecture, n./num. a position, text. a position, tract. a treatise, membr. a member, dub. a dubium, sess. a part, can. a chapter, ad an ad, a verse of Scripture a verse. For Aquinas's Summa: the part as a part (I = 1, I-II = 2, II-II = 3, III = 4), then question and article.

The authorities he cites most, as he names them:
${ abbreviationList(ABBREVIATIONS) }

Answer with every excerpt's id, in order, and its citations ([] for none).`;

// The runs of locators in a paragraph, each with where it begins and ends
// and how many locators it has
const runs = (plain: string): [number, number, number][] => (
  [...plain.matchAll(LOCATOR)].reduce<[number, number, number][]>((all, m) => {
    const last = all.at(-1);
    return last !== undefined && m.index! - last[1] <= RUN_GAP
      ? [...all.slice(0, -1), [last[0], m.index! + m[0].length, last[2] + 1]]
      : [...all, [m.index!, m.index! + m[0].length, 1]];
  }, [])
);

const matched = (pattern: RegExp, text: string): (readonly [number, number])[] => (
  [...text.matchAll(pattern)].map((m) => [m.index!, m.index! + m[0].length] as const)
);

// Suárez's citations: a run of locators after an author's name, or of two
// or more, not one after "ut diximus", "supra"...; Scripture by book and
// chapter; a canon or law by its first words
export const SUAREZ_PROFILE: CitationProfile = {
  spans: (text) => {
    // (italics too: the tags as spaces, its places where they were)
    const words = text.replace(/<\/?i>/g, (m) => ' '.repeat(m.length));
    const named = runs(words).flatMap(([start, end, count]) => {
      const before = words.slice(Math.max(0, start - 40), start);
      const name   = NAME.exec(before);
      const his    = name !== null && !NOT_NAMES.has(name[1]!);
      return OWN.test(before) && !his
        ? []
        : his || count >= 2 ? [[start, end] as const] : [];
    });
    return [...named, ...matched(SCRIPTURE, words), ...matched(LAW, words)];
  },
  prompt:        PROMPT,
  abbreviations: ABBREVIATIONS,
};
