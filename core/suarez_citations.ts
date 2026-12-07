// Linking citations of Francisco Suárez to his works in the Vivès edition
// (see core/suarez_works.ts): by its volume and page, when the citation says
// it's that edition's ("Opera Omnia (Paris: Vivès, 1856), XXV, 64"),
// pointed at the work on that page; or by the work its title names and its
// place there: by book and chapter ("De Legibus, II, c. 6, n. 2", "De
// Angelis, VIII, 12", "De Gratia, I, 8, 46"), by treatise, book and
// chapter in the Opus de religione ("de Religione, tr. 7, lib. 2, c. 6",
// "De Religione, III, l. 1, c. 4"; a treatise or book cited by its own
// title: "De Voto, lib. 4, c. 8"), by prolegomenon ("De Gratia, proleg. 4,
// c. 8"), by disputation and section ("Metaph. disp. 22, sect. 3", "De
// Fide, disp. XVIII, s. 2", "Disp. Met. 30"). A work over volumes is cited
// as one: the place is looked for in each (the disputation in the volume
// that has it). A paragraph's number ("n. 10") is left out: the pages
// aren't divided by paragraph. A title alone, no place read, is the work
// (its first volume). Pure functions; core/citation_relinking.ts links
// them.
import { workAt, type QuaracchiWork } from './quaracchi_works.ts';
import type { DivisionType } from './quaracchi_divisions.ts';
import type { CitationPart } from './summa_thml.ts';

// Suárez ("Suarez", "Suárez", "F. Suarez", "Suares", "Suar.", "Suarius")
export const SUAREZ_AUTHOR = /\bsu[aá]r(?:ez|es|ius|ii|io|\.|\b)/i;

export type SuarezCitation = { author: string, title: string, location: string, raw: string };

// A work as cited: the works it is (after "suarez-", a volume each), and the
// parts its title gives (a treatise or book of it cited by its own title)
type Title = { pattern: RegExp, works: string[], given?: CitationPart[] };

const RELIGIONE = ['de-religione-1', 'de-religione-2', 'de-religione-3', 'de-religione-4', 'de-religione-5'];
const tract     = (treatise: number, book?: number): CitationPart[] => [
  { type: 'treatise', value: treatise }, ...(book === undefined ? [] : [{ type: 'book', value: book }]),
];

// (particular before general: "De Missae sacrificio" before "De
// Sacramentis", "Defensio fidei" before "De Fide", "De Gratia,
// prolegomena" before "De Gratia")
const TITLES: Title[] = [
  { pattern: /metaph|\bdisp\w*\.?\s*met|\bmet\.\s*disp/, works: ['disputationes-metaphysicae-1', 'disputationes-metaphysicae-2'] },
  { pattern: /censur/, works: ['de-censuris-1', 'de-censuris-2'] },
  { pattern: /defens/, works: ['defensio-fidei'] },
  { pattern: /vera\s+intellig/, works: ['de-vera-intelligentia'] },
  { pattern: /concursu/, works: ['de-concursu'] },
  { pattern: /scient\w*\.?\s*(?:dei\s+)?(?:futur|condit|div|dei)|futurorum\s+cont/, works: ['de-scientia-futurorum-contingentium'] },
  { pattern: /libertat\w*\.?\s*divin/, works: ['de-libertate-divinae-voluntatis'] },
  { pattern: /merit\w*\.?\s*mortif/, works: ['de-meritis-mortificatis'] },
  { pattern: /[ij]ustit\w*\s+(?:dei|qua\b)/, works: ['de-justitia-dei'] },
  { pattern: /grat\w*.*proleg|^\s*proleg/, works: ['de-gratia-prolegomena'] },
  { pattern: /\bgrat|auxili/, works: ['de-gratia-1', 'de-gratia-2', 'de-gratia-3', 'de-gratia-4'] },
  { pattern: /legib|\bde\s+leg\b|\bde\s+leg\./, works: ['de-legibus-1', 'de-legibus-2'] },
  { pattern: /angel/, works: ['de-angelis'] },
  { pattern: /opere\s+sex|opific|sex\s+dier|\bop\.?\s*(?:vi|sex)\s*dier/, works: ['de-opere-sex-dierum'] },
  { pattern: /^\s*(?:tract\w*\s+)?de\s+anima\b/, works: ['de-anima'] },
  { pattern: /reprob/, works: ['de-praedestinatione'], given: [{ type: 'book', value: 5 }] },
  { pattern: /pr(?:ae|æ|e)dest/, works: ['de-praedestinatione'] },
  { pattern: /trinit/, works: ['de-trinitate'] },
  { pattern: /attrib\w*\.?\s*neg/, works: ['de-divina-substantia'], given: [{ type: 'book', value: 2 }] },
  { pattern: /attrib\w*\.?\s*pos/, works: ['de-divina-substantia'], given: [{ type: 'book', value: 3 }] },
  { pattern: /essentia\s+dei|divin\w*\s+subst|attribut|^\s*de\s+deo\s*(?:uno)?\s*$/, works: ['de-divina-substantia'] },
  { pattern: /ultim\w*\s+fine|fine\s+hom/, works: ['de-ultimo-fine-hominis'] },
  { pattern: /voluntar/, works: ['de-voluntario-et-involuntario'] },
  { pattern: /bonitat|malit/, works: ['de-bonitate-et-malitia'] },
  { pattern: /passion|\bhabitib/, works: ['de-passionibus-et-habitibus'] },
  { pattern: /vitiis|peccat/, works: ['de-vitiis-et-peccatis'] },
  { pattern: /\bsimon/, works: RELIGIONE, given: tract(3, 4) },
  { pattern: /orat(?:ione|\.)|horis\s+can|devotion/, works: RELIGIONE, given: tract(4) },
  { pattern: /[ij]ur(?:amento|am\.)|adjurat/, works: RELIGIONE, given: tract(5) },
  { pattern: /\bvot(?:o|is|i)\b|\bde\s+vot\./, works: RELIGIONE, given: tract(6) },
  { pattern: /statu\s+(?:religionis|perfect)/, works: RELIGIONE, given: tract(7) },
  { pattern: /societ\w*\s+[ij]esu/, works: RELIGIONE, given: tract(10) },
  { pattern: /religi|\brelig\./, works: RELIGIONE },
  { pattern: /myst\w*\.?\s*(?:vit|christi)|vitae\s+christi/, works: ['de-mysteriis-vitae-christi'] },
  { pattern: /incarn/, works: ['de-incarnatione-1', 'de-incarnatione-2'] },
  { pattern: /euch|\bmiss(?:a|ae|æ)\b|sacrif/, works: ['de-sacramentis-1', 'de-sacramentis-2'] },
  { pattern: /p(?:oe|œ|ae|æ|e)nit|extr\w*\.?\s*unct|indulg/, works: ['de-poenitentia'] },
  { pattern: /sacram|\bsacr\.|bapt|confirm/, works: ['de-sacramentis-1', 'de-sacramentis-2'] },
  { pattern: /\bfid(?:e|\.)/, works: ['de-fide'] },
  { pattern: /\bspe\b/, works: ['de-spe'] },
  { pattern: /c(?:h)?arit/, works: ['de-caritate'] },
];

// The title a citation names, from its title and place ("De Gratia",
// "proleg. 4"), else its raw text
const titleOf = (c: SuarezCitation): Title | undefined => (
  [`${ c.title } ${ c.location }`, c.raw.replace(SUAREZ_AUTHOR, '')]
    .map((text) => text.toLowerCase())
    .map((text) => TITLES.find((t) => t.pattern.test(text)))
    .find((t) => t !== undefined)
);

const ROMAN: Record<string, number> = { i: 1, v: 5, x: 10, l: 50, c: 100 };

const numberOf = (numeral: string): number => (
  /^\d+$/.test(numeral)
    ? Number(numeral)
    : [...numeral.toLowerCase()].reduce((sum, l, i, all) => {
        const v = ROMAN[l] ?? 0;
        return sum + (v < (ROMAN[all[i + 1] ?? ''] ?? 0) ? -v : v);
      }, 0)
);

// A label's division ("tr.", "lib.", "l.", "c.", "cap.", "disp.", "d.",
// "sect.", "s.", "proleg."), a paragraph's ("n.", "nn.", "nr."), or none
const LABEL = /\b(tr|tract\w*|lib|liber|l|bk|book|b|capp|caput|cap|chap|ch|cc|c|disp\w*|d|sect\w*|sec|s|proleg\w*|prol|nn|nr|num|no|n)\.?\s*(\d{1,3}|[ivxl]{1,7})\b(?![a-z])|\b(\d{1,3}|[ivxl]{1,7})\b(?![a-z])/gi;

const labelled = (label: string): DivisionType | 'paragraph' => {
  const l = label.toLowerCase();
  return /^(?:tr|tract)/.test(l) ? 'treatise'
    : /^(?:lib|liber|l|bk|book|b)$/.test(l) ? 'book'
      : /^(?:capp|caput|cap|chap|ch|cc|c)$/.test(l) ? 'chapter'
        : /^(?:disp|d$)/.test(l) ? 'disputation'
          : /^(?:sect|sec$|s$)/.test(l) ? 'section'
            : /^prol/.test(l) ? 'prolegomenon'
              : 'paragraph';
};

// The parts of a place, by the levels a work is divided by: its numerals
// labelled ("lib. 2, c. 6", "disp. 22, sect. 3"), and those not labelled in
// the order of the levels not given ("II, c. 6": book 2, chapter 6; "VIII,
// 12", "I, 8, 46": book, chapter, paragraph; "Disp. Met. 30"), up to a
// paragraph's number ("n. 10": the rest left out)
export const suarezPlaceOf = (text: string, levels: DivisionType[]): CitationPart[] => {
  // (not a volume, page or column: "t. 2", "Tom. XXI", "p. 236", "Vol.
  // IV"; nor "q. 83, a. 1", the article of the Summa commented on; nor
  // "loc. cit.", "op. cit.", "Op. II", an opusculum)
  const own   = text
    .replace(/\b(?:t|tom|tomus|vol|pp?|col|cols|q|qu|qq|quaest\w*|a|art|artic\w*|op|opusc\w*)\.?\s*(?:\d+|[ivxl]+)\b\.?/gi, '')
    .replace(/\(.*?\)/g, '')
    // (a paragraph marked "#" or "§": the rest left out)
    .replace(/[#§].*$/, '')
    .replace(/\b(?:loc|op)\.\s*cit\.?/gi, '');
  const given = new Map<DivisionType, number>();
  const loose: number[] = [];

  for (const m of own.matchAll(LABEL)) {
    const kind = m[1] === undefined ? undefined : labelled(m[1]);
    const n    = numberOf(m[2] ?? m[3]!);
    if (kind === 'paragraph') {
      break;
    }
    else if (kind !== undefined && levels.includes(kind) && !given.has(kind)) {
      given.set(kind, n);
    }
    else if (kind === undefined && n > 0) {
      loose.push(n);
    }
  }
  // the numerals not labelled, for the levels not given, in order
  levels.filter((l) => !given.has(l)).forEach((l, i) => {
    if (loose[i] !== undefined) {
      given.set(l, loose[i]!);
    }
  });
  // its parts, outermost first, as far as they run unbroken
  const parts: CitationPart[] = [];
  for (const l of levels) {
    if (!given.has(l)) {
      break;
    }
    parts.push({ type: l, value: given.get(l)! });
  }
  return parts;
};

// A volume and page of the Vivès edition, when the citation names it
// ("Opera Omnia (Paris, Vivès, 1856), XXV, 64", "ed. Vivès, t. 4, p. 312");
// not "(Paris, 1858), I, 634" alone, which may be another's
export const vivesPlace = (text: string): { volume: number, page: number } | undefined => {
  const at = text.search(/viv[eè]s/i);
  const m  = at < 0
    ? null
    : text.slice(at).match(/(?:\bt(?:om)?\.?\s*|\b)([IVXL]{1,6}|\d{1,2})\s*[,:.]\s*(?:pp?\.\s*)?(\d{1,4})\b/i);
  const volume = m === null ? 0 : numberOf(m[1]!);
  return m === null || volume < 1 || volume > 26 ? undefined : { volume, page: Number(m[2]) };
};

// A work's levels, those of the parts before its divisions first (a volume
// of the Opus de religione within a treatise: treatise, book, chapter)
const levelsOf = (work: QuaracchiWork): DivisionType[] => (
  work.places.kind === 'divisions'
    ? [...(work.places.prefix ?? []).map((p) => p.type as DivisionType), ...work.places.levels]
    : []
);

const onPage = (rows: { parts: CitationPart[] }[], place: CitationPart[], n: number): boolean => rows.some((row) => (
  place.slice(0, n).every((p, i) => row.parts[i]?.type === p.type && row.parts[i]?.value === p.value)
));

// The works a citation of Suárez names by its title, of these works (those
// held), the first of a work over volumes first
export const suarezWorksNamed = (c: SuarezCitation, works: QuaracchiWork[]): QuaracchiWork[] => {
  const title = SUAREZ_AUTHOR.test(c.author) ? titleOf(c) : undefined;
  return title === undefined ? [] : title.works.flatMap((id) => works.filter((w) => w.id === `suarez-${ id }`));
};

// The work a citation of Suárez names, whether a place in it is read or not
export const suarezWorkNamed = (c: SuarezCitation, works: QuaracchiWork[]): string | undefined => (
  suarezWorksNamed(c, works)[0]?.id
);

// The work and places a citation of Suárez cites, of these works (those
// held); undefined when it's not his, or names none of them nor a page of
// the Vivès edition, or no place in it is on their pages. pagesOf: a
// work's pages' places, the place cut to as much of it as they have.
export const suarezPlace = (
  c: SuarezCitation, works: QuaracchiWork[], pagesOf: (bookId: string) => { parts: CitationPart[] }[],
): { bookId: string, places: CitationPart[][] } | undefined => {
  const his    = SUAREZ_AUTHOR.test(c.author);
  const vives  = his ? vivesPlace(`${ c.location } ${ c.raw }`) : undefined;
  const atPage = vives === undefined ? undefined : workAt(works, vives.volume, vives.page);
  const title  = his ? titleOf(c) : undefined;
  const named  = suarezWorksNamed(c, works);
  const text   = c.location.trim().length > 0 ? c.location : c.raw.replace(SUAREZ_AUTHOR, '').replace(/^[^,]*,/, '');
  // in the first volume of the work whose pages have it: the place (the
  // parts its title gives first), as much of it as a page there has
  const found  = named.map((work) => {
    const given = title?.given ?? [];
    const place = [...given, ...suarezPlaceOf(text, levelsOf(work).filter((l) => !given.some((g) => g.type === l)))];
    const n     = [3, 2, 1].find((k) => k <= place.length && onPage(pagesOf(work.id), place, k)) ?? 0;
    return { work, place: place.slice(0, n) };
  }).find((f) => f.place.length > 0);

  if (atPage !== undefined && vives !== undefined) {
    return { bookId: atPage.id, places: [[{ type: 'page', value: vives.page }]] };
  }
  else if (found !== undefined) {
    return { bookId: found.work.id, places: [found.place] };
  }
  else {
    return undefined;
  }
};
