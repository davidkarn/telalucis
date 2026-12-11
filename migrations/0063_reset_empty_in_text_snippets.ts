import { Kysely, sql } from 'kysely';

// The source snippets of citations in their text (no footnote identifier: the Patrologia's
// Scripture) cached empty by fill-source-snippets before it could make them, set back to
// missing, to be made once more (see makeSourceSnippets in model/citation_source_pages.ts).
// Until now a page's citations made these again each time it was shown, since an empty one
// couldn't be told from one of these; from now on an empty snippet is one not found, and kept.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`update citations set source_snippet = null
    where source_footnote_identifier = '' and source_snippet = ''`.execute(db);
}

// Nothing to undo: the snippets are made again as they're needed
export async function down(): Promise<void> {}
