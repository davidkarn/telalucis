// The books readers have notes on that aren't in the library (queue-noted-
// books): their Kindle clippings' books whose notes are on no book held, by
// the title and author the Kindle gives them. Those held after all, or
// queued, are left; the rest are looked for on archive.org (see
// lib/archive_search.ts) and queued for OCR when a public copy is found.
// Pure functions.
import { citationShouldBeSkipped, sameAuthor, sameTitle } from './citation_matching.ts';

export type NotedWork = { title: string, author: string, notes: number };

type Named = { title: string, author: string };

// A Kindle title as it'd be cited: without the edition or series the
// Kindle store adds in brackets ("Paradise Lost (Penguin Classics)", "The
// Ancient City: ... (Illustrated)") or after a comma ("On Writing Well,
// 30th Anniversary Edition"), and without its subtitle
export const notedTitle = (title: string): string => {
  const bare = title
    .replace(/\s*[([][^)\]]*[)\]]\s*/g, ' ')
    .replace(/,\s*[^,]*\bedition\b.*$/i, '')
    .replace(/\s+/g, ' ')
    .trim();
  const main = bare.split(/\s*[:;]\s+|\s+-\s+/)[0]!.trim();
  return main.length > 0 ? main : bare;
};

export type NotedPlan = {
  // to look for on archive.org, as cited
  search: NotedWork[],
  // held (their notes not found in it)
  held: (NotedWork & { bookId: string })[],
  // queued already
  queued: NotedWork[],
  // without a title or author to look for
  skipped: NotedWork[],
};

// Which noted works to look for: not those held or queued already (by title
// and author), nor those without both
export const notedPlan = (
  works: NotedWork[], books: (Named & { id: string })[], queued: Named[],
): NotedPlan => works.reduce<NotedPlan>((plan, w) => {
  const work   = { ...w, title: notedTitle(w.title), author: w.author.trim() };
  const isWork = (b: Named) => sameTitle(work.title, b.title) && sameAuthor(work.author, b.author);
  const book   = books.find(isWork);

  if (citationShouldBeSkipped(work.author, work.title)) {
    return { ...plan, skipped: [...plan.skipped, work] };
  }
  else if (book !== undefined) {
    return { ...plan, held: [...plan.held, { ...work, bookId: book.id }] };
  }
  else if (queued.some(isWork)) {
    return { ...plan, queued: [...plan.queued, work] };
  }
  else {
    return { ...plan, search: [...plan.search, work] };
  }
}, { search: [], held: [], queued: [], skipped: [] });
