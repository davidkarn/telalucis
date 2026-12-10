// The Catalog of Copyright Entries' renewals, 1950-1991, as transcribed
// into tab-separated files (https://github.com/tfmorris/cce-renewals; see
// core/copyright_records.ts): downloaded once into output/cce-renewals
// (about 110 MB), and read into an index of the renewals of works of the
// years asked for, by their titles' first words.
import fs from 'node:fs/promises';
import path from 'node:path';
import { titleKeys, type Renewal } from '../core/copyright_records.ts';

const REPO    = 'tfmorris/cce-renewals';
const DIR     = 'output/cce-renewals';
const HEADERS = { 'User-Agent': 'references-copyright-records/1.0' };

// Download the files not downloaded yet; the files
const download = async(): Promise<string[]> => {
  await fs.mkdir(DIR, { recursive: true });
  const had = (await fs.readdir(DIR)).filter((f) => f.endsWith('.tsv'));
  if (had.length > 0) {
    return had.map((f) => path.join(DIR, f));
  }

  const res = await fetch(`https://api.github.com/repos/${ REPO }/contents/data`, { headers: HEADERS });
  if (!res.ok) {
    throw new Error(`listing ${ REPO }: ${ res.status } ${ res.statusText }`);
  }
  const files = ((await res.json()) as { name: string, download_url: string | null }[])
    .filter((f) => f.name.endsWith('.tsv') && f.download_url !== null);
  for (const f of files) {
    const file = await fetch(f.download_url!, { headers: HEADERS });
    if (!file.ok) {
      throw new Error(`downloading ${ f.name }: ${ file.status } ${ file.statusText }`);
    }
    // (written whole, under another name first, so a failed download leaves none)
    await fs.writeFile(path.join(DIR, `${ f.name }.part`), Buffer.from(await file.arrayBuffer()));
    await fs.rename(path.join(DIR, `${ f.name }.part`), path.join(DIR, f.name));
    console.log(`  downloaded ${ f.name }`);
  }
  return files.map((f) => path.join(DIR, f.name));
};

export type RenewalIndex = { find: (title: string) => Renewal[], size: number };

// The renewals of works registered from `from` through `to` (or, with no
// date of registration, renewed 26-29 years after), found by the first
// words of the titles of books
export const loadRenewals = async(from: number, to: number): Promise<RenewalIndex> => {
  const byKey = new Map<string, Renewal[]>();
  let size    = 0;

  for (const file of await download()) {
    const [header, ...lines] = (await fs.readFile(file, 'utf8')).split('\n');
    const col                = new Map(header!.split('\t').map((h, i) => [h.trim(), i]));
    const at                 = (cells: string[], name: string) => (cells[col.get(name) ?? -1] ?? '').trim();

    for (const line of lines.filter((l) => l.length > 0)) {
      const cells   = line.split('\t');
      const odat    = Number(at(cells, 'odat').slice(0, 4));
      const rdat    = Number(at(cells, 'rdat').slice(0, 4));
      const inYears = odat > 0 ? odat >= from && odat <= to : rdat >= from + 26 && rdat <= to + 29;
      if (inYears) {
        const r: Renewal = {
          title:     at(cells, 'title'),
          author:    at(cells, 'author'),
          oreg:      at(cells, 'oreg'),
          odat:      at(cells, 'odat'),
          id:        at(cells, 'id'),
          rdat:      at(cells, 'rdat'),
          claimants: at(cells, 'claimants'),
          source:    'CCE renewals',
        };
        for (const key of titleKeys(r.title)) {
          const of = byKey.get(key);
          if (of === undefined) {
            byKey.set(key, [r]);
          }
          else {
            of.push(r);
          }
        }
        size++;
      }
    }
  }

  return {
    size,
    find: (title) => [...new Set(titleKeys(title).flatMap((k) => byKey.get(k) ?? []))],
  };
};
