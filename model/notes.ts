// Readers' notes and their folders (notes, note_folders; see core/notes.ts
// and migrations/0049_create_notes.ts): a reader's folders, with how many
// notes each holds, and their notes, all of them, in no folder or in one;
// making, changing and deleting them. Every query is of one reader's own: a
// note or folder of someone else's is as good as none.
import { sql, type Kysely } from 'kysely';
import type { Database } from '../api/database.ts';
import {
  containsPattern, type NewNote, type Note, type NoteChange, type NoteFolder, type NotePrinted, type NotesFilter,
  type NotesShown,
} from '../core/notes.ts';
import {
  descendantIds, placeRefusal, renamesMovingUp, type FolderChange, type NoteOfBook, type SplitPlan,
} from '../core/note_folders.ts';

// How many notes a list shows, the latest first
const NOTES_LISTED = 1000;

type FolderRow = {
  id: string, name: string, parent_id: string | null, card_code: string, note_count: number, created_at: Date,
};

// Folders as listed, each with its notes counted with those of the folders
// in it
const foldersOf = (rows: FolderRow[]): NoteFolder[] => {
  const refs = rows.map((r) => ({ id: r.id, name: r.name, parentId: r.parent_id }));
  const own  = new Map(rows.map((r) => [r.id, r.note_count]));

  return rows.map((r) => ({
    id:         r.id,
    name:       r.name,
    parentId:   r.parent_id,
    cardCode:   r.card_code,
    noteCount:  r.note_count,
    totalCount: r.note_count + descendantIds(refs, r.id).reduce((n, id) => n + (own.get(id) ?? 0), 0),
    createdAt:  r.created_at.toISOString(),
  }));
};

type NoteRow = {
  id: string, folder_id: string | null, book_id: string | null, book_title: string | null,
  book_author: string | null, page_number: number | null, printed_page_number: string, quote: string,
  body: string, created_at: Date, updated_at: Date, kindle_title: string | null,
  kindle_author: string | null, kindle_page: string | null, location_start: number | null,
  location_end: number | null, title: string, body_html: string, tags: string[], version: number,
  card_id: string, printed: NotePrinted,
};

const noteOf = (r: NoteRow): Note => ({
  id:                r.id,
  folderId:          r.folder_id,
  bookId:            r.book_id,
  bookTitle:         r.book_title ?? '',
  bookAuthor:        r.book_author ?? '',
  pageNumber:        r.page_number,
  printedPageNumber: r.printed_page_number,
  kindle:            r.kindle_title === null ? null : {
    title:         r.kindle_title,
    author:        r.kindle_author ?? '',
    page:          r.kindle_page,
    locationStart: r.location_start,
    locationEnd:   r.location_end,
  },
  title:             r.title,
  quote:             r.quote,
  body:              r.body,
  bodyHtml:          r.body_html,
  tags:              r.tags,
  version:           r.version,
  createdAt:         r.created_at.toISOString(),
  updatedAt:         r.updated_at.toISOString(),
  cardId:            r.card_id,
  printed:           r.printed,
});

// SQL: a hash of what a note says as a card (its title, quote, text and
// tags), kept when it's printed, to tell whether it's changed since
const contentHashSql = sql<string>`md5(concat_ws(chr(31), n.title, n.quote, n.body_html, array_to_string(n.tags, chr(31))))`;

// SQL: whether a note (with its print, p) was never printed as cards, is
// printed as it is, or changed since
const printedSql = sql<NotePrinted>`case when p.note_id is null then 'never'
  when p.content_hash = ${ contentHashSql } then 'printed' else 'changed' end`;

// A reader's notes with their books' titles and authors (a book no longer
// held: none), and where on a Kindle those from its clippings are
const notesWithBooks = (db: Kysely<Database>, userId: string) => (
  db.selectFrom('notes as n')
    .leftJoin('books as b', 'b.id', 'n.book_id')
    .leftJoin('kindle_clippings as k', 'k.note_id', 'n.id')
    .leftJoin('note_prints as p', 'p.note_id', 'n.id')
    .select([
      'n.id', 'n.folder_id', 'n.book_id', 'b.title as book_title', 'b.author as book_author',
      'n.page_number', 'n.printed_page_number', 'n.quote', 'n.body', 'n.created_at', 'n.updated_at',
      'k.kindle_title', 'k.kindle_author', 'k.kindle_page', 'k.location_start', 'k.location_end',
      'n.title', 'n.body_html', 'n.tags', 'n.version', 'n.card_id', printedSql.as('printed'),
    ])
    .where('n.user_id', '=', userId)
);

// A reader's folders, by name, with how many notes each holds
const findFolders = async(db: Kysely<Database>, userId: string): Promise<NoteFolder[]> => {
  const rows = await db.selectFrom('note_folders as f')
    .select([
      'f.id', 'f.name', 'f.parent_id', 'f.card_code', 'f.created_at',
      sql<number>`(select count(*)::int from notes n where n.folder_id = f.id)`.as('note_count'),
    ])
    .where('f.user_id', '=', userId)
    .orderBy(sql`lower(f.name)`)
    .orderBy('f.id')
    .execute();

  return foldersOf(rows);
};

// Whether a folder is the reader's
const ownsFolder = async(db: Kysely<Database>, userId: string, folderId: string): Promise<boolean> => (
  await db.selectFrom('note_folders').select('id')
    .where('id', '=', folderId).where('user_id', '=', userId)
    .executeTakeFirst() !== undefined
);

// SQL: a note's book's title and author; a note on no book, the Kindle's
const bookTitleSql  = sql<string>`coalesce(b.title, k.kindle_title, '')`;
const bookAuthorSql = sql<string>`coalesce(b.author, k.kindle_author, '')`;

// SQL: the note has this word in its title, quote, text, tags, or its book's
// title or author
const hasWordSql = (word: string) => {
  const pattern = containsPattern(word);
  return sql<boolean>`(n.title ilike ${ pattern } or n.quote ilike ${ pattern } or n.body ilike ${ pattern }
    or ${ bookTitleSql } ilike ${ pattern } or ${ bookAuthorSql } ilike ${ pattern }
    or array_to_string(n.tags, ' ') ilike ${ pattern })`;
};

// SQL: the note has this tag (case aside)
const hasTagSql = (tag: string) => sql<boolean>`exists (
  select 1 from unnest(n.tags) as t(tag) where lower(t.tag) = lower(${ tag })
)`;

// SQL: the note is of those filtered for (see NotesFilter)
const filteredSql = (filter: NotesFilter) => sql.join([
  sql<boolean>`true`,
  ...filter.words.map(hasWordSql),
  ...(filter.title === null ? [] : [sql`${ bookTitleSql } ilike ${ containsPattern(filter.title) }`]),
  ...(filter.author === null ? [] : [sql`${ bookAuthorSql } ilike ${ containsPattern(filter.author) }`]),
  ...(filter.tag === null ? [] : [hasTagSql(filter.tag)]),
  ...(filter.after === null ? [] : [sql`n.created_at >= ${ filter.after }`]),
  ...(filter.unprinted ? [sql`(p.note_id is null or p.content_hash <> ${ contentHashSql })`] : []),
], sql` and `);

export type NotesFound = { items: Note[], total: number };

// A reader's notes, the latest first: all of them, those in no folder, or
// those in one of their folders, narrowed to those filtered for; at most
// NOTES_LISTED, with how many there are in all
const findNotes = async(
  db: Kysely<Database>, userId: string, shown: NotesShown, filter: NotesFilter,
): Promise<NotesFound> => {
  const base = notesWithBooks(db, userId)
    .select(sql<number>`count(*) over ()::int`.as('total'))
    .where(sql<boolean>`${ filteredSql(filter) }`);
  // the folder's, and with nested, those of the folders in it
  const folderIds = !('folderId' in shown)
    ? []
    : [shown.folderId, ...(shown.nested ? descendantIds(await folderRefs(db, userId), shown.folderId) : [])];
  const rows      = await ('folderId' in shown
    ? base.where('n.folder_id', 'in', folderIds)
    : 'unfiled' in shown
      ? base.where('n.folder_id', 'is', null)
      : base)
    .orderBy('n.created_at', 'desc')
    .orderBy('n.id', 'desc')
    .limit(NOTES_LISTED)
    .execute();

  return { items: rows.map(noteOf), total: rows[0]?.total ?? 0 };
};

export type NotesBook = { title: string, author: string, noteCount: number };

// The books of a reader's notes (a note on no book: the Kindle's), by title,
// with how many notes each has
const findNotesBooks = async(db: Kysely<Database>, userId: string): Promise<NotesBook[]> => {
  const rows = await db.selectFrom('notes as n')
    .leftJoin('books as b', 'b.id', 'n.book_id')
    .leftJoin('kindle_clippings as k', 'k.note_id', 'n.id')
    .select([
      bookTitleSql.as('title'), bookAuthorSql.as('author'), sql<number>`count(*)::int`.as('note_count'),
    ])
    .where('n.user_id', '=', userId)
    .groupBy([bookTitleSql, bookAuthorSql])
    .orderBy(sql`lower(${ bookTitleSql })`)
    .execute();

  return rows.map((r) => ({ title: r.title, author: r.author, noteCount: r.note_count }));
};

const findNote = async(db: Kysely<Database>, userId: string, id: string): Promise<Note | undefined> => {
  const row = await notesWithBooks(db, userId).where('n.id', '=', id).executeTakeFirst();
  return row === undefined ? undefined : noteOf(row);
};

// What was made, or why not: a page or folder that isn't there, or a note
// changed since the version a change was made from (as it is now)
export type Made<T> = { made: T } | { refused: 'no-page' | 'no-folder' } | { refused: 'conflict', note: Note };

// Make a note on a page of a book held (its printed page number kept as the
// page has it now), or on none, in a folder of the reader's or none
const createNote = async(db: Kysely<Database>, userId: string, note: NewNote): Promise<Made<Note>> => {
  const page = note.bookId === null || note.pageNumber === null
    ? { printed_page_number: '' }
    : await db.selectFrom('pages').select('printed_page_number')
      .where('book_id', '=', note.bookId).where('page_number', '=', note.pageNumber)
      .executeTakeFirst();

  if (page === undefined) {
    return { refused: 'no-page' };
  }
  else if (note.folderId !== null && !await ownsFolder(db, userId, note.folderId)) {
    return { refused: 'no-folder' };
  }
  else {
    const { id } = await db.insertInto('notes')
      .values({
        user_id:             userId,
        folder_id:           note.folderId,
        book_id:             note.bookId,
        page_number:         note.pageNumber,
        printed_page_number: page.printed_page_number,
        quote:               note.quote,
        body:                note.body,
        body_html:           note.bodyHtml,
        body_markdown:       note.bodyMarkdown,
        title:               note.title,
        tags:                note.tags,
      })
      .returning('id')
      .executeTakeFirstOrThrow();

    return { made: (await findNote(db, userId, id))! };
  }
};

// Change a note's text, title, tags or folder (refused when it's not of the
// version the change was made from, if given); undefined when it isn't the
// reader's
const updateNote = async(
  db: Kysely<Database>, userId: string, id: string, change: NoteChange,
): Promise<Made<Note> | undefined> => {
  if (change.folderId !== undefined && change.folderId !== null && !await ownsFolder(db, userId, change.folderId)) {
    return { refused: 'no-folder' };
  }
  else {
    const result = await db.updateTable('notes')
      .set({
        ...(change.body === undefined ? {} : { body: change.body }),
        ...(change.bodyHtml === undefined ? {} : { body_html: change.bodyHtml }),
        ...(change.bodyMarkdown === undefined ? {} : { body_markdown: change.bodyMarkdown }),
        ...(change.title === undefined ? {} : { title: change.title }),
        ...(change.tags === undefined ? {} : { tags: change.tags }),
        ...(change.folderId === undefined ? {} : { folder_id: change.folderId }),
      })
      .where('id', '=', id)
      .where('user_id', '=', userId)
      .$if(change.baseVersion !== undefined, (q) => q.where('version', '=', change.baseVersion!))
      .executeTakeFirst();
    const note   = await findNote(db, userId, id);

    if (note === undefined) {
      return undefined;
    }
    else if (result.numUpdatedRows === 0n) {
      return { refused: 'conflict', note };
    }
    else {
      return { made: note };
    }
  }
};

// The Markdown notes' text was last written as (null: written as HTML)
const findNotesMarkdown = async(
  db: Kysely<Database>, userId: string, ids: string[],
): Promise<Map<string, string | null>> => {
  const rows = ids.length === 0
    ? []
    : await db.selectFrom('notes').select(['id', 'body_markdown'])
      .where('user_id', '=', userId).where('id', 'in', ids)
      .execute();
  return new Map(rows.map((r) => [r.id, r.body_markdown]));
};

// A reader's notes on a page of a book, the earliest first
const findPageNotes = async(
  db: Kysely<Database>, userId: string, bookId: string, pageNumber: number,
): Promise<Note[]> => (
  (await notesWithBooks(db, userId)
    .where('n.book_id', '=', bookId)
    .where('n.page_number', '=', pageNumber)
    .orderBy('n.created_at')
    .orderBy('n.id')
    .execute()).map(noteOf)
);

// Some of a reader's notes, by id (those that aren't theirs left out)
const findNotesById = async(db: Kysely<Database>, userId: string, ids: string[]): Promise<Note[]> => (
  ids.length === 0
    ? []
    : (await notesWithBooks(db, userId).where('n.id', 'in', ids).orderBy('n.id').execute()).map(noteOf)
);

// Delete one of a reader's notes; whether there was one to delete
const deleteNote = async(db: Kysely<Database>, userId: string, id: string): Promise<boolean> => {
  const result = await db.deleteFrom('notes').where('id', '=', id).where('user_id', '=', userId).executeTakeFirst();
  return result.numDeletedRows > 0n;
};

// Move some of a reader's notes to one of their folders (null: none); how many
// were moved (another's notes left alone)
const moveNotes = async(
  db: Kysely<Database>, userId: string, noteIds: string[], folderId: string | null,
): Promise<Made<number>> => {
  if (folderId !== null && !await ownsFolder(db, userId, folderId)) {
    return { refused: 'no-folder' };
  }
  else {
    const result = await db.updateTable('notes').set({ folder_id: folderId })
      .where('user_id', '=', userId)
      .where('id', 'in', noteIds)
      .executeTakeFirst();

    return { made: Number(result.numUpdatedRows) };
  }
};

// Delete some of a reader's notes; how many were deleted (a Kindle clipping's
// isn't made again: see core/kindle_clippings.ts)
const deleteNotes = async(db: Kysely<Database>, userId: string, noteIds: string[]): Promise<number> => {
  const result = await db.deleteFrom('notes')
    .where('user_id', '=', userId)
    .where('id', 'in', noteIds)
    .executeTakeFirst();

  return Number(result.numDeletedRows);
};

// A reader's folders, as the checks on them take them
const folderRefs = async(db: Kysely<Database>, userId: string) => (
  (await findFolders(db, userId)).map((f) => ({ id: f.id, name: f.name, parentId: f.parentId }))
);

// A folder made, or why it wasn't
export type FolderMade = { made: NoteFolder } | { refused: string };

// Make a folder, at the top or in another of the reader's (see placeRefusal)
const createFolder = async(
  db: Kysely<Database>, userId: string, name: string, parentId: string | null = null,
): Promise<FolderMade> => db.transaction().execute(async(trx) => {
  const refused = placeRefusal(await folderRefs(trx, userId), null, parentId, name);

  if (refused !== null) {
    return { refused };
  }
  else {
    const { id } = await trx.insertInto('note_folders')
      .values({ user_id: userId, name, parent_id: parentId })
      .returning('id')
      .executeTakeFirstOrThrow();
    return { made: (await findFolders(trx, userId)).find((f) => f.id === id)! };
  }
});

// Rename one of a reader's folders, or move it into another (null: to the
// top); undefined when it isn't theirs
const updateFolder = async(
  db: Kysely<Database>, userId: string, id: string, change: FolderChange,
): Promise<FolderMade | undefined> => db.transaction().execute(async(trx) => {
  const folders  = await folderRefs(trx, userId);
  const folder   = folders.find((f) => f.id === id);
  const name     = change.name ?? folder?.name ?? '';
  const parentId = change.parentId === undefined ? folder?.parentId ?? null : change.parentId;
  const refused  = folder === undefined ? null : placeRefusal(folders, id, parentId, name);

  const code = change.cardCode === undefined || folder === undefined
    ? null
    : await cardCodeRefusal(trx, userId, id, change.cardCode);

  if (folder === undefined) {
    return undefined;
  }
  else if (refused !== null) {
    return { refused };
  }
  else if (code !== null) {
    return { refused: code };
  }
  else {
    await trx.updateTable('note_folders')
      .set({ name, parent_id: parentId, ...(change.cardCode === undefined ? {} : { card_code: change.cardCode }) })
      .where('id', '=', id).where('user_id', '=', userId)
      .execute();
    return { made: (await findFolders(trx, userId)).find((f) => f.id === id)! };
  }
});

// Why a folder can't have a card code: another of the reader's folders has
// it, or the card ids of notes it didn't number begin with it (null: it
// can). Its own code may be kept.
const cardCodeRefusal = async(
  db: Kysely<Database>, userId: string, folderId: string, code: string,
): Promise<string | null> => {
  const folder = await db.selectFrom('note_folders').select('card_code')
    .where('id', '=', folderId).where('user_id', '=', userId)
    .executeTakeFirst();
  const other  = await db.selectFrom('note_folders').select('name')
    .where('user_id', '=', userId).where('card_code', '=', code).where('id', '<>', folderId)
    .executeTakeFirst();
  const used   = await db.selectFrom('notes').select('card_id')
    .where('user_id', '=', userId).where('card_id', 'like', `${ code }-%`)
    .executeTakeFirst();

  if (folder?.card_code === code) {
    return null;
  }
  else if (other !== undefined) {
    return `The folder "${ other.name }" has the card code ${ code }`;
  }
  else if (used !== undefined) {
    return `The card code ${ code } has been used (${ used.card_id }): choose another`;
  }
  else {
    return null;
  }
};

// Mark a reader's notes printed as cards, as they are now; how many were
const markPrinted = async(db: Kysely<Database>, userId: string, noteIds: string[]): Promise<number> => {
  const result = await sql`
    insert into note_prints (note_id, printed_at, content_hash)
    select n.id, now(), ${ contentHashSql } from notes n
    where n.user_id = ${ userId } and n.id = any(${ noteIds }::bigint[])
    on conflict (note_id) do update set printed_at = excluded.printed_at, content_hash = excluded.content_hash`
    .execute(db);
  return Number(result.numAffectedRows ?? 0);
};

// Delete one of a reader's folders, what it held moved up into its own (its
// folders renamed where one there has the same name); whether there was one
// to delete
const deleteFolder = async(db: Kysely<Database>, userId: string, id: string): Promise<boolean> => (
  db.transaction().execute(async(trx) => {
    const folders = await folderRefs(trx, userId);
    const folder  = folders.find((f) => f.id === id);

    if (folder === undefined) {
      return false;
    }
    else {
      const renames = renamesMovingUp(folders, id);
      for (const child of folders.filter((f) => f.parentId === id)) {
        await trx.updateTable('note_folders')
          .set({ parent_id: folder.parentId, name: renames.get(child.id) ?? child.name })
          .where('id', '=', child.id)
          .execute();
      }
      await trx.updateTable('notes').set({ folder_id: folder.parentId })
        .where('user_id', '=', userId).where('folder_id', '=', id)
        .execute();
      await trx.deleteFrom('note_folders').where('id', '=', id).where('user_id', '=', userId).execute();
      return true;
    }
  })
);

// The notes of one of a reader's folders (its own), with their books' titles
// and authors (a note on no book: the Kindle's, else none), to split by book
const findFolderNotesBooks = async(db: Kysely<Database>, userId: string, folderId: string): Promise<NoteOfBook[]> => (
  (await db.selectFrom('notes as n')
    .leftJoin('books as b', 'b.id', 'n.book_id')
    .leftJoin('kindle_clippings as k', 'k.note_id', 'n.id')
    .select(['n.id', bookTitleSql.as('title'), bookAuthorSql.as('author')])
    .where('n.user_id', '=', userId)
    .where('n.folder_id', '=', folderId)
    .orderBy('n.id')
    .execute()).map((r) => ({ noteId: r.id, title: r.title, author: r.author }))
);

// Split one of a reader's folders by book, as planned (see splitPlan): the
// folders made in it, and the notes moved into them (those still in it)
const splitFolder = async(
  db: Kysely<Database>, userId: string, folderId: string, plan: SplitPlan,
): Promise<{ created: number, moved: number }> => db.transaction().execute(async(trx) => {
  let created = 0;
  let moved   = 0;

  for (const folder of plan.folders) {
    const id = folder.folderId ?? (await trx.insertInto('note_folders')
      .values({ user_id: userId, name: folder.name, parent_id: folderId })
      .returning('id')
      .executeTakeFirstOrThrow()).id;
    created += folder.folderId === null ? 1 : 0;
    moved   += Number((await trx.updateTable('notes').set({ folder_id: id })
      .where('user_id', '=', userId)
      .where('folder_id', '=', folderId)
      .where('id', 'in', folder.noteIds)
      .executeTakeFirst()).numUpdatedRows);
  }
  return { created, moved };
});

// The folders in one of a reader's folders merged into it: their notes moved
// into it, and they deleted
const mergeSubfolders = async(
  db: Kysely<Database>, userId: string, folderId: string,
): Promise<{ moved: number, deleted: number }> => db.transaction().execute(async(trx) => {
  const inside = descendantIds(await folderRefs(trx, userId), folderId);

  if (inside.length === 0) {
    return { moved: 0, deleted: 0 };
  }
  else {
    const moved = await trx.updateTable('notes').set({ folder_id: folderId })
      .where('user_id', '=', userId).where('folder_id', 'in', inside)
      .executeTakeFirst();
    await trx.deleteFrom('note_folders').where('user_id', '=', userId).where('id', 'in', inside).execute();
    return { moved: Number(moved.numUpdatedRows), deleted: inside.length };
  }
});

export type NotesTag = { tag: string, noteCount: number };

// The tags of a reader's notes, by name (case aside; as first written), with
// how many notes have each
const findTags = async(db: Kysely<Database>, userId: string): Promise<NotesTag[]> => {
  const rows = await sql<{ tag: string, note_count: number }>`
    select min(t.tag) as tag, count(distinct n.id)::int as note_count
    from notes n cross join unnest(n.tags) as t(tag)
    where n.user_id = ${ userId }
    group by lower(t.tag)
    order by lower(min(t.tag))
  `.execute(db);

  return rows.rows.map((r) => ({ tag: r.tag, noteCount: r.note_count }));
};

export const NoteQueries = {
  findFolders,
  findNotes,
  findNote,
  findNotesById,
  findNotesMarkdown,
  findNotesBooks,
  findFolderNotesBooks,
  findPageNotes,
  findTags,
  ownsFolder,
};

export const NoteActions = {
  createNote,
  markPrinted,
  updateNote,
  deleteNote,
  moveNotes,
  deleteNotes,
  createFolder,
  updateFolder,
  deleteFolder,
  splitFolder,
  mergeSubfolders,
};
