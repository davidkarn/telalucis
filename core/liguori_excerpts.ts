// The citations in St. Alphonsus Liguori's own text (see core/liguori_works.ts),
// not in footnotes but inline, in its paragraphs: "Ità Less. lib. 2 c. 11 d.
// 21. Bon. d. 1 q. 3 p. 2.", "Sanch. de Matrim. t. 2. l. 7. d. 72. n. 5",
// "S. Th. 2. 2 q. 104 art. 5". The Gauthier edition prints them in italics.
// Each is found by its shape (citationExcerpts: an italic run with a locator
// in it, "l. 2", "n. 5", "loc. cit."; or an abbreviated name before one, in
// plain text) and sent with a little of the text around it, forty or so in a
// request (see
// excerptRequests) in reading order (so "ibid." and "loc. cit." can be read from
// the one before), to an LLM, which reads each excerpt's citations, his
// authorities' abbreviations expanded (see ABBREVIATIONS), and leaves out
// what isn't one ("Art. 444." of a code, a date). Each is then saved as a
// citation of the block its excerpt is from. Pure functions; the CLI's
// import-liguori --citations sends the requests (see core/inline_citations.ts).
import {
  abbreviationList, citationExcerpts as excerptsOf, fullNamer, type CitationProfile, type Excerpt,
} from './inline_citations.ts';
import type { Page } from '../types.ts';

// A locator: "l. 2", "lib. 3", "c. 11", "n. 5", "q. 104", "art. 5", "tr. 1",
// "d. 72", "disp. 3", "dub. 2", "p. 2", "t. 2", "sect. 4", "§ 2", "dist.
// 18"; "loc. cit.", "ibid."
const LOCATOR = /\b(?:l|lib|c|cap|n|num|q|art|a|tr|tract|d|disp|dub|p|part|t|tom|sect|s|v|dist|in)\.?\s*\d|§\s*\d|\b(?:loc\.|ibid|cit\.)/i;

// An abbreviated name and a locator after it, in plain text: "Sanchez 2.
// mor. c. 12", "Laym. l. 1 tr. 1 c. 5 n. 2"
const PLAIN = /\b[A-Z][a-z]{2,9}\.?\s*(?:(?:\d+|[a-z]{1,6})\.\s*){0,2}(?:l|lib|c|n|q|tr|d|disp|p|t)\.\s*\d[\w\s.,§]{0,40}/g;

// The authorities Liguori cites most, as he abbreviates them
export const ABBREVIATIONS: [string, string][] = [
  ['S. Th., D. Th., S. Thom., Angel.', 'Thomas Aquinas (Summa Theologiae: "2. 2 q. 104 art. 5" is II-II, q. 104, a. 5; "1. 2" is I-II; "3 p." the Tertia Pars)'],
  ['Laym.', 'Paul Laymann, Theologia Moralis'], ['Salm.', 'Salmanticenses, Cursus Theologiae Moralis'],
  ['Bus., Busemb.', 'Hermann Busenbaum, Medulla Theologiae Moralis'], ['Bon., Bonac.', 'Martino Bonacina'],
  ['Croix, Lacroix', 'Claude Lacroix, Theologia Moralis'], ['Less.', 'Leonardus Lessius, De Justitia et Jure'],
  ['Sanch.', 'Tomás Sánchez (de Matrim.: De Sancto Matrimonii Sacramento; in Dec.: Opus Morale in Praecepta Decalogi)'],
  ['Suar.', 'Francisco Suárez'], ['Pal., Palaus', 'Ferdinand de Castro Palao, Opus Morale'],
  ['Lugo, Card. de Lugo', 'Juan de Lugo'], ['Viva', 'Domenico Viva'], ['Roncag., Ronc.', 'Felix Potestas Roncaglia'],
  ['Elbel.', 'Benjamin Elbel, Theologia Moralis'], ['Spor.', 'Patritius Sporer, Theologia Moralis'],
  ['Holzm.', 'Holzmann, Theologia Moralis'], ['Az., Azor.', 'Juan Azor, Institutiones Morales'],
  ['Tol.', 'Francisco de Toledo'], ['Fill.', 'Vincenzo Filliucci, Quaestiones Morales'],
  ['Dian.', 'Antonino Diana, Resolutiones Morales'], ['Tamb.', 'Tommaso Tamburini'],
  ['Conc.', 'Daniele Concina, Theologia Christiana'], ['Cont. Tourn.', 'Continuator of Tournely'],
  ['Habert.', 'Louis Habert'], ['Wigandt', 'Martin Wigandt'], ['Molin.', 'Luis de Molina'],
  ['Vasq.', 'Gabriel Vázquez'], ['Valent.', 'Gregorio de Valencia'], ['Sylv.', 'Sylvester Prierias, Summa Sylvestrina'],
  ['Nav.', 'Martín de Azpilcueta (Navarrus)'], ['Cajet., Cajet. Sum.', 'Cajetan'],
  ['Trid., Conc. Trid.', 'Council of Trent ("Sess. 24 c. 12 de Ref.")'],
  ['Bulla Coenae, Bull.', 'papal bulls; Ben. XIV, Bened. XIV: Benedict XIV (de Syn.: De Synodo Dioecesana)'],
  ['c. ... de ..., cap. ..., l. ... ff., Cod.', 'canon law (Decretals, Decretum: "c. Omnis utriusque, de Poen.") and civil law (Digest "ff.", Code)'],
];

const PROMPT = `You read the citations in excerpts of St. Alphonsus Liguori's Theologia Moralis (and his other moral works): Latin text of the 18th century, OCR'd, the authorities he cites marked _in italics_ where the edition prints them so. The excerpts are in reading order.

For each excerpt, list every work it cites, with its place: an author's work ("Laym. l. 1 tr. 1 c. 5 n. 2"), Scripture ("Matth. 5. 28"), Aquinas ("S. Th. 2. 2 q. 104 art. 5"), a council, a papal bull, canon or civil law. An author named alone, with no place ("Suar. Laym. etc."), is cited too: give his work as the title if you know it, else an empty title, and an empty location.

Leave out:
- Liguori's references to his own work ("ut dixi n. 45", "V. infra lib. 5 n. 12", "supra n. 120", "Vide dicenda l. 7 n. 302");
- what isn't a citation: a number of the text's own paragraphs, a date ("28. Febr."), a sum of money, an article of a code numbered on its own ("Art. 444.");
- "ibid.", "loc. cit." or "l. c." when the work it refers to isn't in this excerpt or the one before; when it is, cite that work again with this place.

For each citation:
- author: the author's name in full, as usually given in English ("Paul Laymann", "Thomas Aquinas"); for Scripture "Bible"; for a council its name ("Council of Trent"); for canon or civil law "Corpus Juris Canonici" or "Corpus Juris Civilis".
- title: the work's title in full where you know it ("Theologia Moralis", "Summa Theologiae", "De Sancto Matrimonii Sacramento"); for Scripture the book's name ("Matthew"); else as cited.
- collection, issue: null.
- location: the place as cited ("l. 1 tr. 1 c. 5 n. 2"); for Aquinas's Summa Theologiae, in the standard form instead: "I-II, q. 94, a. 1", "II-II, q. 104, a. 5, ad 3", "III, q. 80, a. 4", "Suppl., q. 41, a. 1".
- raw: the citation's own text, exactly as in the excerpt, without the underscores.
- locationsCited: its parts, in order: l./lib. a book, tr. a treatise, c./cap. a chapter, d./disp./dub. a dubium for "dub.", else a part, q. a question, art. an article, p./punct./sect./§ a part, n./num. a position, t./tom. a volume, dist. a distinction, a verse of Scripture a verse. For Aquinas's Summa: the part as a part (I = 1, I-II = 2, II-II = 3, III = 4), then question and article.

The abbreviations of the authorities he cites most:
${ abbreviationList(ABBREVIATIONS) }

Answer with every excerpt's id, in order, and its citations ([] for none).`;

// Liguori's citations: an italic run with a locator in it, or an
// abbreviated name before one in plain text
export const LIGUORI_PROFILE: CitationProfile = {
  spans: (text, plain) => [
    ...[...text.matchAll(/<i>(.*?)<\/i>/gs)]
      .filter((m) => LOCATOR.test(m[1]!))
      .map((m) => [m.index!, m.index! + m[0].length] as const),
    ...[...plain.matchAll(PLAIN)].map((m) => [m.index!, m.index! + m[0].length] as const),
  ],
  prompt:        PROMPT,
  abbreviations: ABBREVIATIONS,
};

// The excerpts of Liguori's pages with citations in them
export const citationExcerpts = (pages: Pick<Page, 'pageNumber' | 'blocks'>[]): Excerpt[] => (
  excerptsOf(pages, LIGUORI_PROFILE)
);

// An author's name in full, when it's one of the authorities he cites most
export const fullName = fullNamer(ABBREVIATIONS);
