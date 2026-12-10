// The Copyright Office's public records (publicrecords.copyright.gov),
// searched by title through the API its site uses (undocumented, and no key
// needed), for renewals (see core/copyright_records.ts): its records since
// 1978, and some of its card catalog's. Answers are cached in
// output/copyright_office_cache.json, so a title is searched once; requests
// are spaced a second apart.
import fs from 'node:fs';
import type { Renewal } from '../core/copyright_records.ts';

const API        = 'https://api.publicrecords.copyright.gov/search_service_external/simple_search_dsl';
const CACHE_FILE = 'output/copyright_office_cache.json';

// The parts of a record this reads
type Hit = {
  title_concatenated?: string, title_of_work?: string, registration_number?: string | string[],
  registration_date?: string, representative_date?: string,
  claimants_list?: { claimant_full_name?: string }[], claimant?: string | string[],
};

const cache: Record<string, Renewal[]> = fs.existsSync(CACHE_FILE)
  ? JSON.parse(fs.readFileSync(CACHE_FILE, 'utf8'))
  : {};

let lastRequest = 0;

const pause = (ms: number) => new Promise((r) => setTimeout(r, ms));

const one = (v: string | string[] | undefined): string => (Array.isArray(v) ? v.join('; ') : v ?? '');

// A record as a renewal, when it's one (its number RE..., or R... of the card catalog's)
const renewalOf = (h: Hit): Renewal | null => {
  const id = one(h.registration_number).replace(/\s+/g, '');
  return /^RE?\d/.test(id)
    ? {
        title:     one(h.title_concatenated ?? h.title_of_work),
        author:    '',
        oreg:      '',
        odat:      '',
        id,
        rdat:      h.registration_date ?? h.representative_date ?? '',
        claimants: (h.claimants_list ?? []).map((c) => c.claimant_full_name ?? '').join('; ') || one(h.claimant),
        source:    'Copyright Office',
      }
    : null;
};

// The renewals of works with titles like this one (at most 50 records read)
export const searchRenewals = async(title: string): Promise<Renewal[]> => {
  const key = title.toLowerCase().trim();
  if (key in cache) {
    return cache[key]!;
  }

  const query = new URLSearchParams({
    query:            title,
    field_type:       'title',
    type_of_query:    'keyword',
    page_number:      '1',
    records_per_page: '50',
    sort_field:       'representative_date',
    sort_order:       'asc',
    highlight:        'false',
    model:            '',
  });
  for (let attempt = 1; ; attempt++) {
    await pause(Math.max(0, lastRequest + 1000 - Date.now()));
    lastRequest = Date.now();
    const res   = await fetch(`${ API }?${ query }`, { headers: { 'User-Agent': 'Mozilla/5.0 (references-copyright-records)' } });

    if (res.ok) {
      const hits     = ((await res.json()) as { data?: { hit?: Hit }[] }).data ?? [];
      const renewals = hits.map((d) => renewalOf(d.hit ?? (d as Hit))).filter((r): r is Renewal => r !== null);
      cache[key]     = renewals;
      fs.mkdirSync('output', { recursive: true });
      fs.writeFileSync(CACHE_FILE, JSON.stringify(cache));
      return renewals;
    }
    else if ((res.status === 429 || res.status >= 500) && attempt < 3) {
      await pause(5000 * attempt);
    }
    else {
      throw new Error(`Copyright Office search: ${ res.status } ${ res.statusText }`);
    }
  }
};
