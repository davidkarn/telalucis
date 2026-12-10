// The years archive.org gives its items (their date and year fields), a
// batch of items a search (see core/publication_years.ts). Requests are
// spaced a second apart, and tried again when archive.org is busy.
const ARCHIVE_BASE = process.env.ARCHIVE_BASE ?? 'https://archive.org';

// Items a search: few enough for its address to stay short (archive.org
// refuses one of 100: 400)
export const ITEMS_A_SEARCH = 50;

export type ArchiveDate = { identifier: string, date?: unknown, year?: unknown };

let lastRequest = 0;

const pause = (ms: number) => new Promise((r) => setTimeout(r, ms));

// The date and year fields of those of these items archive.org has
export const findArchiveDates = async(ids: string[]): Promise<ArchiveDate[]> => {
  const q   = `identifier:(${ ids.map((id) => `"${ id.replace(/"/g, '') }"`).join(' OR ') })`;
  const url = `${ ARCHIVE_BASE }/advancedsearch.php?q=${ encodeURIComponent(q) }`
    + `&fl[]=identifier&fl[]=date&fl[]=year&rows=${ ids.length }&output=json`;

  for (let attempt = 1; ; attempt++) {
    await pause(Math.max(0, lastRequest + 1000 - Date.now()));
    lastRequest = Date.now();
    const res   = await fetch(url, { headers: { 'User-Agent': 'references-publication-years/1.0' } });

    if (res.ok) {
      return ((await res.json()) as { response?: { docs?: ArchiveDate[] } }).response?.docs ?? [];
    }
    else if ((res.status === 429 || res.status >= 500) && attempt < 3) {
      await pause(5000 * attempt);
    }
    else {
      throw new Error(`archive.org search: ${ res.status } ${ res.statusText }`);
    }
  }
};
