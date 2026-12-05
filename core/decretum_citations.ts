// The places citations of Gratian's Decretum cite, as its pages are placed
// (see core/decretum_places.ts): "c. 4, Dist. 50" ([part 1, distinction 50,
// chapter 4]), "Can. 5. Caus. 23. q. 3", "27, quæst. 2, cap. Si quis"
// ([part 2, cause 27, question 2]: a canon cited by its first words is
// placed at its question), "C. Ita diligere debet, c. 4. q. 3" (cause 4: a
// "C." or "c." before a question is its cause's), "C. Non debet (10.)"
// (its number in brackets), "de pœnit. Dist. V, cap. Falsas" ([part 2,
// cause 33, question 3, distinction 5]), "de Consecr. d. 5. c. 26" ([part
// 3, distinction 5, chapter 26]). Pure functions; core/citation_relinking.ts
// links them.
import type { CitationPart } from './summa_thml.ts';

const ROMAN: Record<string, number> = { i: 1, v: 5, x: 10, l: 50, c: 100 };

const value = (n: string): number => (
  /^\d+$/.test(n)
    ? Number(n)
    : [...n.toLowerCase()].reduce((sum, ch, k, all) => sum + (ROMAN[ch]! < (ROMAN[all[k + 1] ?? ''] ?? 0) ? -ROMAN[ch]! : ROMAN[ch]!), 0)
);

const N = String.raw`(\d{1,3}|[ivxlc]{1,7})\b`;
// (a label: not the "Qu" of "Qui admissa", its "i" read as a numeral)
const Q = String.raw`(?:q|qu|qq|qu(?:æ|ae|e)st\w*|question)(?:\.|\b)\s*`;

const find = (pattern: RegExp, text: string): number | undefined => {
  const m = pattern.exec(text);
  return m === null ? undefined : value(m[1]!);
};

// The place a citation of the Decretum cites, as a group of parts; [] for
// none read ("ibid.", a canon by its first words alone)
export const decretumPlaces = (c: { location: string, raw: string }): CitationPart[][] => {
  const text     = `${ c.location } ${ c.raw }`;
  const penance  = /\bde\s+p(?:oe|œ|æ|e)n/i.test(text);
  const consecr  = /\bde\s+cons/i.test(text);
  const distinct = find(new RegExp(String.raw`\b(?:d|dist|distinct\w*)\.?\s*` + N, 'i'), text);
  // a cause before its question: "Caus. 23. q. 3", "C. 23, q. 5", "27, quæst. 2"
  // ("xxxiii q. III" too: a bare numeral, Arabic or Roman, before a question)
  const causeQ   = new RegExp(String.raw`(?:\b(?:c|ca|caus|causa)\.?\s*|(?:^|[\s,;(])(?=(?:\d{1,3}|[ivxlc]{1,7})[\s.,]*${ Q }(?:\d|[ivxlc])))` + N + String.raw`[\s.,]*` + Q + N, 'i').exec(text);
  const cause    = causeQ === null ? undefined : value(causeQ[1]!);
  const question = causeQ === null ? undefined : value(causeQ[2]!);
  // a canon's number, not the cause's: "c. 4", "cap. 26", "can. 5", "(10.)"
  const rest     = causeQ === null ? text : text.replace(causeQ[0], ' ');
  const canon    = find(new RegExp(String.raw`\b(?:c|cap|can|canon)\.?\s*(\d{1,3})\b(?!\s*[,.]?\s*${ Q }\d)`, 'i'), rest)
    ?? find(/\((\d{1,3})\.?\)/, rest);
  const withCanon = (where: CitationPart[]) => (canon === undefined ? where : [...where, { type: 'chapter', value: canon }]);

  if (penance && distinct !== undefined) {
    return [withCanon([
      { type: 'part', value: 2 }, { type: 'cause', value: 33 }, { type: 'question', value: 3 },
      { type: 'distinction', value: distinct },
    ])];
  }
  else if (consecr && distinct !== undefined) {
    return [withCanon([{ type: 'part', value: 3 }, { type: 'distinction', value: distinct }])];
  }
  else if (cause !== undefined && question !== undefined) {
    return [withCanon([{ type: 'part', value: 2 }, { type: 'cause', value: cause }, { type: 'question', value: question }])];
  }
  else if (distinct !== undefined) {
    return [withCanon([{ type: 'part', value: 1 }, { type: 'distinction', value: distinct }])];
  }
  else {
    return [];
  }
};
