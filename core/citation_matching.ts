import { jaroWinkler } from '../lib/lib.ts';

// also re-joins words broken at a line end by the OCR: "Knowabil- ity" -> "knowability"
export const fold = (s: string) => (
  s.normalize('NFKD')
    .replace(/[\u0300-\u036f]/g, '')
    .toLowerCase()
    .replace(/(\p{L})[-\u00ad]\s+(\p{Ll})/gu, '$1$2')
);

// "Christian Philosophy: God, 2nd ed" / ", Chapter XV" / ", vol. II" -> "Christian Philosophy: God"
export const citedTitle = (s: string) =>
  s.replace(/,\s*(?:\d+(?:st|nd|rd|th)\s+ed|ed\.|edition|chapter|chap\.|ch\.|vol|vols|book|bk|part|pt|tom|tome|lib|p\.|pp\.)(?![a-z]).*$/i, '').trim();

const ROMAN: Record<string, number> = { i: 1, v: 5, x: 10, l: 50, c: 100 };

const romanToInt = (r: string) => (
  [...r]
    .reduce(
      (n, ch, k, a) => {
        const v = ROMAN[ch],
              next  = ROMAN[a[k + 1]] ?? 0;
        return n + (v < next ? -v : v);
      },
      0
    )
);

export const volumeOf = (s: string | null | undefined): number | null => {
  const m = (s ?? '').match(/\b(?:vol|vols|volume|tom)\.?\s*([ivxlc]+|\d+)\b/i);

  if (!m) {
    return null;
  }
  else {
    return /^\d+$/.test(m[1])
      ? +m[1]
      : romanToInt(m[1].toLowerCase());
  }
};

export const titleOrAuthorTokens = (s: string) => (
  fold(s)
    .replace(/&/g, ' and ')
    .split(/[^a-z0-9]+/)
    .filter(Boolean)
    .map((t) => (t === 'st' ? 'saint' : t))
);

// main title: before the first ":" / ";" (subtitle) -- "Christian philosophy, God; being ..." -> "christian philosophy god"
const mainTitle = (s: string) => titleOrAuthorTokens(
  citedTitle(s)
    .split(/[:;]|\s[-\u2014]\s|,?\s+by\s+|,\s*or,?\s+/i)[0]
);


const tokenListStartsWith = (long: string[], short: string[]) => (
  short.length > 0
    && short.every((t, i) => long[i] === t)
);

const tokenListContains = (long: string[], short: string[]) => {
  for (let i = 0; i + short.length <= long.length; i++) {
    if (short.every((t, j) => long[i + j] === t)) {
      return true;
    }
  }

  return false;
};

const ARTICLES = new Set([
  'a', 'an', 'the', 'le', 'la', 'les', 'l', 'der', 'die', 'das', 'il', 'lo', 'el'
]);

export const dropArticle = (t: string[]) => (
  t.length > 1 && ARTICLES.has(t[0])
    ? t.slice(1)
    : t
);

export const sameTitle = (citedRaw: string, otherRaw: string): boolean => {
  // "The Sacraments" ~ "The Sacraments, Vol. II: The Holy Eucharist"
  const cited = citedTitle(citedRaw) || citedRaw;
  const other = citedTitle(otherRaw) || otherRaw;
  const c     = dropArticle(titleOrAuthorTokens(cited));
  const o     = dropArticle(titleOrAuthorTokens(other));

  if (!c.length || !o.length) {
    return false;
  }
  else if (c.join(' ') === o.join(' ')) {
    return true;
  }
  else {
    const cm = dropArticle(mainTitle(cited));
    const om = dropArticle(mainTitle(other));

    const couldBeTitleWithSubtitle = (short: string[], long: string[]) => (
      short.length >= 3 || long.length <= short.length + 2
    );

    if (c.length >= 2 && tokenListStartsWith(o, c) && couldBeTitleWithSubtitle(c, o)) {
      return true;
    }
    else if (om.length >= 2 && tokenListStartsWith(c, om) && couldBeTitleWithSubtitle(om, c)) {
      return true;
    }
      // equal main titles ("Epistemology" ~ "Epistemology, or the Theory of Knowledge");
      // the author must match too
    else if (cm.length >= 1 && cm.join(' ') === om.join(' ') && (cm.length >= 2 || c.length === cm.length)) {
      return true;
    }
    // "De Deo Creante et Elevante" in "Tractatus de Deo creante et elevante":
    // a run of 3+ words covering most of it
    else if (c.length >= 3 && tokenListContains(om, c) && c.length / om.length >= 0.6) {
      return true;
    }
    else {
      // (the words they begin with set aside, the rest alike too: Jaro-Winkler
      // weighs a shared beginning heavily, and "Quaestiones disputatae de
      // veritate" isn't "Quaestiones disputatae de potentia Dei")
      const shared = c.findIndex((t, i) => o[i] !== t);
      const restC  = shared < 0 ? [] : c.slice(shared);
      const restO  = shared < 0 ? o.slice(c.length) : o.slice(shared);
      const rests  = restsAlike(restC, restO);
      return c.join(' ').length >= 12
        && jaroWinkler(c.join(' '), o.join(' ')) >= 0.93
        && rests;
    }
  }
};

// How alike a word must be to another to be it misspelled ("Hermae",
// "Hermas"; "Geroch", "Gerhoh")
const ALIKE_WORDS = 0.85;

// A word as compared: "æ" and "œ" spelled out, "j" as "i" ("Græcorum",
// "Graecorum"; "Iesu", "Jesu")
const folded = (t: string) => t.replace(/æ/g, 'ae').replace(/œ/g, 'oe').replace(/j/g, 'i');

// Whether one word is another, misspelled or abbreviated ("ess", "essentia";
// "s", "sancto"); not another word ending with it ("physics",
// "metaphysics")
const alikeWord = (a: string, b: string): boolean => {
  const [x, y] = [folded(a), folded(b)];
  return x === y || x.startsWith(y) || y.startsWith(x)
    || (!x.endsWith(y) && !y.endsWith(x) && jaroWinkler(x, y) >= ALIKE_WORDS);
};

// Words left out of the comparison of what follows two titles' shared
// beginning
const SMALL_WORDS = new Set(['of', 'the', 'de', 'et', 'and', 'a', 'an', 'in', 'on', 'du', 'des', 'la', 'le']);

// Whether the words after two titles' shared beginning are one title's
// misspelled, abbreviated or in another order: each of the fewer's words
// like one of the other's ("vitae spiritualis" ~ "spiritualis vitae",
// "hermae" ~ "of hermas", "s" ~ "sancto"; not "veritate" ~ "potentia dei")
const restsAlike = (a: string[], b: string[]): boolean => {
  const [fewer, more] = [a, b].map((r) => r.filter((t) => !SMALL_WORDS.has(t))).sort((x, y) => x.length - y.length);
  return fewer!.every((t) => more!.some((u) => alikeWord(t, u)));
};

const NAME_NOISE = new Set([
  'st', 'saint', 'rev', 'fr', 'dr', 'prof', 'mgr', 'card', 'cardinal', 'bp', 'bishop', 'pope',
  'sj', 'op', 'osb', 'ofm', 'de', 'di', 'du', 'del', 'della', 'des', 'von', 'van', 'der',
  'den', 'le', 'la', 'da', 'of', 'and', 'the', 'ed', 'tr', 'trans'
]);

// "Pohle-Preuss" -> [pohle, preuss]; "J. T. Driscoll" -> [driscoll]; "Thomas Aquinas" -> [thomas, aquinas]
export const surnames = (author: string): string[] => (
  titleOrAuthorTokens(author)
    .filter(
      (t) => t.length > 2
        && !NAME_NOISE.has(t)
        && !/^\d+$/.test(t)
    )
);

// The names that must match: "Pohle-Preuss" -> both parts; "Driscoll, John T. (John Thomas), 1866-" -> the part
// before the comma; "J. T. Driscoll" -> the last name.
export const keyNames = (author: string): string[] => {
  if (author.includes(',')) {
    return surnames(author.split(',')[0]);
  }
  else if (/\p{L}-\p{L}/u.test(author)) {
    return surnames(author);
  }
  else {
    const last = surnames(author).pop();
    return last ? [last] : [];
  }
};

export const sameAuthor = (cited: string, other: string): boolean => {
  const keys = keyNames(cited);
  const o    = new Set(surnames(other));

  return keys.length > 0 && keys.some((k) => o.has(k));
};

export const citationShouldBeSkipped = (author: string, title: string) => (
  !author.trim()
    || !title.trim()
    || /^bible$/i.test(author.trim())
    || titleOrAuthorTokens(title).join('').length < 4
);
