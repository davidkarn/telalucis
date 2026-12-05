import { Kysely, PostgresDialect } from 'kysely';
import pg from 'pg';
import { ALIAS_WORKS, relinkPlan, type WorkPages } from './core/citation_relinking.ts';
import { citedFatherWork } from './core/fathers_citations.ts';
import { findCitedPages } from './model/book_pages_to_citations.ts';
import { BookQueries } from './model/books.ts';
import { CollectionQueries } from './model/collections.ts';
import { findAllCitations } from './model/incoming_citations.ts';
const db = new Kysely<any>({ dialect: new PostgresDialect({ pool: new pg.Pool({ connectionString: process.env.DATABASE_URL }) }) });
const GROUPS: [string, RegExp, RegExp][] = [
  ['lombard', /lombard|magister/i, /sent/i],
  ['aquinas', /thomas|aquinas/i, /verit|potentia|^s\.\s*t\.?$|^summa|de malo|virtut|spiritual|quodl|opusc|de anima/i],
  ['gratian', /gratian|corpus juris|^$/i, /decret/i],
  ['augustine', /augustin|^aug/i, /./],
];
const books = await BookQueries.findBookNames(db, undefined);
const held = new Set(books.map((b: any) => b.id));
const collected = (await CollectionQueries.findCollectedBooks(db)).filter((w) => held.has(w.id));
const ids = [...new Set([...ALIAS_WORKS.map((w) => w.bookId), 'summa-theologiae', 'pl-192-965-sententiarum-libri-quatuor', 'pl-187-29-decretum-gratiani-emendatum-et-notationibus-illustratum'])].filter((id) => held.has(id));
const pages = new Map(await Promise.all(ids.map(async (id) => [id, await findCitedPages(db, id)] as const))) as WorkPages;
const all = (await findAllCitations(db)).filter((c) => c.reference_book_id === null);
for (const [name, a, t] of GROUPS) {
  const cs = all.filter((c) => a.test(c.author) && t.test(c.title));
  const plan = relinkPlan(cs, books, pages, new Map(), collected);
  const linked = new Set([...plan.links.map((l) => l.citationId), ...plan.located.flatMap((l) => l.citations.map((x) => x.id))]);
  const rest = cs.filter((c) => !linked.has(c.id));
  const aliased = rest.filter((c) => citedFatherWork(c.author, c.title, c.location, ALIAS_WORKS.filter((w) => held.has(w.bookId))) !== undefined);
  console.log(`== ${name}: ${cs.length} unlinked; the plan links ${linked.size}; of the rest ${aliased.length} match an alias (place unread), ${rest.length - aliased.length} match nothing`);
  const titles = new Map<string, number>();
  for (const c of rest.filter((c) => !aliased.includes(c))) titles.set(`${c.author.slice(0,20)} | ${c.title.slice(0,40)}`, (titles.get(`${c.author.slice(0,20)} | ${c.title.slice(0,40)}`) ?? 0) + 1);
  console.log([...titles].sort((x, y) => y[1] - x[1]).slice(0, 10).map(([k, v]) => `   ${String(v).padStart(4)} ${k}`).join('\n'));
  console.log('   aliased but unplaced, e.g.:', aliased.slice(0, 4).map((c) => `${c.title} | ${c.location}`).join(' ;; '));
}
await db.destroy();
