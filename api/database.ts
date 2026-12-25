// Kysely table types. They mirror migrations/0001_create_book_tables.ts and the shapes in ../types.ts.
import type { ColumnType, Generated } from 'kysely';
import type { CitationLocation, PageBlock } from '../types';
import type { WordSummary } from '../core/latin_words.ts';
import type { LabelledVolume } from '../core/book_layout.ts';
import type { ContentsEntry } from '../core/contents.ts';
import type { ReadingSection } from '../core/reading_sections.ts';

export interface BooksTable {
  id: string,
  title: string,
  author: string,
  url: string | null,
  cover_photo_path: string | null,
  translator: string | null,      // who translated it, for a book read in translation
  journal_issue_id: string | null, // the journal issue it's an article in; null for a book
  // the collection it's printed in (migrations/0046_create_collections.ts),
  // and its first and last volumes there; null for none
  collection_id: ColumnType<string | null, string | null | undefined, string | null>,
  collection_first_volume: ColumnType<number | null, number | null | undefined, number | null>,
  collection_last_volume: ColumnType<number | null, number | null | undefined, number | null>,
  // its text's ('en', 'la'); null when not known
  language: ColumnType<string | null, string | null | undefined, string | null>,
  // the year it was published (the edition held), null when not known (see
  // core/publication_years.ts)
  published_year: ColumnType<number | null, number | null | undefined, number | null>,
  // when it was made and last changed (migrations/0071_add_book_and_citation_times.ts): null
  // for one made before they were kept
  created_at: ColumnType<Date | null, Date | string | null | undefined, Date | string | null>,
  updated_at: ColumnType<Date | null, Date | string | null | undefined, Date | string | null>,
}

// How a book's pages are cited (migrations/0007_create_book_pages_to_citations.ts)
export interface BookPagesToCitationsTable {
  id: Generated<number>,
  book_id: string,
  page_number: number,
  citation_part_1_type: string,
  citation_part_1_value: number,
  citation_part_2_type: string|null,
  citation_part_2_value: number|null,
  citation_part_3_type: string|null,
  citation_part_3_value: number|null,
  citation_part_4_type: string|null,
  citation_part_4_value: number|null,
  citation_part_5_type: string|null,
  citation_part_5_value: number|null,
  citation_part_6_type: string|null,
  citation_part_6_value: number|null,
  citation_part_7_type: string|null,
  citation_part_7_value: number|null,
  citation_part_8_type: string|null,
  citation_part_8_value: number|null,
  // the edition whose numbering the parts are, or null (see
  // migrations/0047_page_citation_editions.ts)
  edition: ColumnType<string | null, string | null | undefined, string | null>,
}

export interface PagesTable {
  book_id: string,
  page_number: number,
  printed_page_number: string,
}

export interface PageBlocksTable {
  id: Generated<string>,          // bigserial: the pg driver returns int8 as a string
  book_id: string,
  page_number: number,
  position: number,
  bbox_x0: number,
  bbox_y0: number,
  bbox_x1: number,
  bbox_y1: number,
  label: PageBlock['label'],
  html: string,
}

export interface CitationsTable {
  id: Generated<string>,
  page_block_id: string,
  source_book_id: string,
  source_footnote_identifier: string,
  source_footnote_page: number,
  reference_book_id: string | null,
  author: string,
  title: string,
  // the journal or other collection the work is in, and its issue cited:
  // null for none, or for citations extracted before they were asked for
  collection: string | null,
  issue: string | null,
  location: string,
  raw: string,
  // the citing book's words around the footnote's marker, cached (see footnoteContext): null until
  // worked out, '' when the marker isn't found
  source_snippet: string | null,
  // when it was made and last changed (migrations/0071_add_book_and_citation_times.ts): null
  // for one made before they were kept
  created_at: ColumnType<Date | null, Date | string | null | undefined, Date | string | null>,
  updated_at: ColumnType<Date | null, Date | string | null | undefined, Date | string | null>,
}

// One place a citation cites (see core/citation_groups.ts): up to 8 parts, in the order the citation
// gives them (chapter 1, verse 2), and the raw label of the locations it came from ("ch. 1, vv.
// 2-4", shared by the rows of a range)
export interface CitationGroupsTable {
  id: Generated<string>,
  citation_id: string,
  raw: string,
  part1_type: CitationLocation['type'],
  part1_value: number,
  part2_type: CitationLocation['type']|null,
  part2_value: number|null,
  part3_type: CitationLocation['type']|null,
  part3_value: number|null,
  part4_type: CitationLocation['type']|null,
  part4_value: number|null,
  part5_type: CitationLocation['type']|null,
  part5_value: number|null,
  part6_type: CitationLocation['type']|null,
  part6_value: number|null,
  part7_type: CitationLocation['type']|null,
  part7_value: number|null,
  part8_type: CitationLocation['type']|null,
  part8_value: number|null,
}

export interface QueuedBookImportsTable {
  id: Generated<string>,          // bigserial
  title: string,
  author: string,
  archive_url: string | null,
  pdf_url: string | null,
  status: 'queued' | 'pending' | 'inProgress' | 'processingContents' | 'imported' | 'importedAndCrawled' | 'complete'
    | 'removed',
  imported_book_id: string | null,
  prioritized_at: Date | null,    // when moved to the top of the queue; null if never
  deprioritized_at: Date | null,  // when moved to the bottom; null if never, or moved to the top since
  created_at: Generated<Date>,
  updated_at: Generated<Date>,    // kept by a trigger: any update sets it
}

// The queued books being OCR'd, each by the run that claimed it
// (migrations/0074_create_queued_book_ocr_claims.ts)
export interface QueuedBookOcrClaimsTable {
  queued_book_id: string,         // bigint
  claimed_by: string,             // the run's name, unique to it
  renewed_at: Generated<Date>,    // renewed while the run works
}

// When each queued book was scanned, imported and crawled, kept by a trigger
// (migrations/0075_create_queued_book_milestones.ts)
export interface QueuedBookMilestonesTable {
  queued_book_id: string,         // bigint
  milestone: 'scanned' | 'imported' | 'crawled',
  reached_at: Date | null,        // null when it isn't known
  pages: number | null,           // scanned only, when the scan gave them
}

// Insights passed to the LLM when extracting citations from footnotes
export interface FootnoteExtractionInsightsTable {
  id: Generated<string>,          // bigserial
  insight: string,
  // 1 (seen in a wide number of texts) to 5 (very obscure); null until scored
  score: number | null,
  created_at: Generated<Date>,
}

// An insight's keywords: words and abbreviations as printed in the footnotes it's relevant to
// (migrations/0023_create_footnote_extraction_insight_keywords.ts); one per insight, ignoring case
export interface FootnoteExtractionInsightKeywordsTable {
  id: Generated<string>,          // bigserial
  insight_id: string,
  keyword: string,
  created_at: Generated<Date>,
}

// Each of a book's pages' citations counted, by page number (a JSON object), cached
// (migrations/0024_create_page_cited_counts_cache.ts; model/page_cited_counts_cache.ts)
export interface PageCitedCountsCacheTable {
  book_id: string,
  counts: ColumnType<Record<string, number>, string, string>,
  created_at: Generated<Date>,
}

// What GET /books/{bookId}/pages/{pageId}/citations answers for a page, cached
// (migrations/0061_create_page_citations_cache.ts; model/page_citations_cache.ts)
export interface PageCitationsCacheTable {
  book_id: string,
  page_number: number,
  citations: ColumnType<unknown, string, string>,
  created_at: Generated<Date>,
}

// A page a citation's group cites (migrations/0067_create_citations_book_pages.ts;
// model/citations_book_pages.ts): by the parts of one of the page's book_pages_to_citations
// rows (parts: how many), or by its printed number (0)
export interface CitationsBookPagesTable {
  citation_id: string,
  group_id: string,
  source_book_id: string,
  book_id: string,
  page_number: number,
  parts: number,
}

// How each book is laid out, its volumes, table of contents and reading sections, stored
// (migrations/0068_create_book_layouts.ts; model/book_layouts.ts)
export interface BookLayoutsTable {
  book_id: string,
  volumes: ColumnType<LabelledVolume[], string, string>,
  contents: ColumnType<ContentsEntry[], string, string>,
  // its reading sections (migrations/0070_add_book_layouts_sections.ts)
  sections: ColumnType<ReadingSection[], string | undefined, string>,
  // LAYOUT_VERSION (core/book_layout.ts) when it was made
  version: Generated<number>,
  created_at: Generated<Date>,
}

// The citations of each cited book counted, cached
// (migrations/0059_create_book_cited_counts_cache.ts; model/book_cited_counts_cache.ts)
export interface BookCitedCountsCacheTable {
  book_id: string,
  n: number,
}

// Another id a book goes by: citations pointing at alternate_id count as citations of book_id
export interface AlternateIdsTable {
  book_id: string,
  alternate_id: string,
}

// How likely a book is to be in the public domain, as an LLM judged it (see
// core/copyright_status.ts), with notes on why. A book can have several checks.
export interface CopyrightStatusCheckTable {
  id: Generated<string>,          // bigserial
  book_id: string,
  copyright_status: 'likely_public_domain' | 'probably_public_domain' | 'doubtful_public_domain'
    | 'likely_copyrighted',
  notes: Generated<string>,
  manual: Generated<boolean>,     // set by hand in the admin panel, not judged by an LLM
  created_at: Generated<Date>,
  updated_at: Generated<Date>,    // kept by a trigger: any update sets it
}

// The proper names of parts of a work ("Isaias", "Prima Pars"), by the
// citation parts that make them; part2..part4 null for a top-level part
// (migrations/0019_create_book_part_names.ts)
export interface BookPartNamesTable {
  id: Generated<string>,          // bigserial
  book_id: string,
  part1_type: string,
  part1_value: number,
  part2_type: string | null,
  part2_value: number | null,
  part3_type: string | null,
  part3_value: number | null,
  part4_type: string | null,
  part4_value: number | null,
  name: string,
}

// Authors, and the names they go by, their own among them: each name is one
// author's (ignoring case). migrations/0020_create_authors.ts
export interface AuthorsTable {
  id: Generated<string>,          // bigserial
  name: string,
  created_at: Generated<Date>,
  updated_at: Generated<Date>,    // kept by a trigger: any update sets it
}

// A book's authors, in order (position, from 0): none for a book with none
// ("Anonymous"). migrations/0028_create_book_authors.ts
// A book's body text in passages, for searching by meaning and by words (see core/passages.ts and
// migrations/0030_create_passages.ts). search and embedding are written in SQL: search is
// generated from text; embedding is a pgvector halfvec, read and written as its text, "[0.1,...]".
export interface PassagesTable {
  id: Generated<string>,          // bigserial
  book_id: string,
  page_number: number,            // the page it starts on
  end_page_number: number,        // the page it ends on
  position: number,               // its place among its book's passages, from 0
  text: string,
  word_count: number,
  search: ColumnType<string, never, never>,
  embedding: string | null,
  embedding_model: string | null,
  created_at: Generated<Date>,
}

export interface BookAuthorsTable {
  book_id: string,
  author_id: string,
  position: number,
  created_at: Generated<Date>,
}

export interface AlternateAuthorNamesTable {
  id: Generated<string>,          // bigserial
  author_id: string,
  name: string,
  created_at: Generated<Date>,
  updated_at: Generated<Date>,    // kept by a trigger: any update sets it
}

// The names a book goes by, its title among them: one a book's once (ignoring
// case), but books can share one. migrations/0021_create_alternate_book_names.ts
export interface AlternateBookNamesTable {
  id: Generated<string>,          // bigserial
  book_id: string,
  name: string,
  created_at: Generated<Date>,
  updated_at: Generated<Date>,    // kept by a trigger: any update sets it
}

// Journals and their issues, whose articles are books (books.journal_issue_id)
// (migrations/0027_create_journals.ts)
export interface JournalsTable {
  id: Generated<string>,          // bigserial
  name: string,
  created_at: Generated<Date>,
  updated_at: Generated<Date>,    // kept by a trigger: any update sets it
}

// Collections of works in numbered volumes ("Patrologia Latina"; see
// migrations/0046_create_collections.ts)
export interface CollectionsTable {
  id: Generated<string>,          // bigserial
  name: string,
  created_at: Generated<Date>,
  updated_at: Generated<Date>,    // kept by a trigger: any update sets it
}

export interface JournalIssuesTable {
  id: Generated<string>,          // bigserial
  journal_id: string,
  start_date: ColumnType<Date, Date | string, Date | string>,   // the period the issue covers
  end_date: ColumnType<Date, Date | string, Date | string>,
  created_at: Generated<Date>,
  updated_at: Generated<Date>,    // kept by a trigger: any update sets it
}

// A reader signed in with Google (see core/user_auth.ts). google_id is the account's "sub".
export interface UsersTable {
  id: Generated<string>,          // bigserial
  google_id: string,
  email: string,
  email_verified: boolean,
  name: string,
  picture_url: string | null,
  // when an admin suspended their use of the chat (null: not), and why
  chat_suspended_at: ColumnType<Date | null, Date | null | undefined, Date | null>,
  chat_suspension_reason: Generated<string>,
  last_signed_in_at: Generated<Date>,
  created_at: Generated<Date>,
  updated_at: Generated<Date>,    // kept by a trigger: any update sets it
}

// What a reader's chat message or its answer was stopped or marked for (see
// migrations/0050_create_chat_flags.ts and core/chat_guardrails.ts)
export type ChatFlagKind = 'outside' | 'leaked' | 'uncited' | 'too_fast';

export interface ChatFlagsTable {
  id: Generated<string>,          // bigserial
  user_id: string,
  conversation_id: string | null,
  kind: ChatFlagKind,
  content: Generated<string>,     // the reader's message
  created_at: Generated<Date>,
}

// A reader's chat with an LLM about the collection, and its messages (see
// core/chats.ts and migrations/0035_create_conversations.ts). deleted_at: when
// the reader deleted it; its messages still count toward the day's limits.
export interface ConversationsTable {
  id: Generated<string>,          // bigserial
  user_id: string,
  title: string,
  deleted_at: Date | null,
  created_at: Generated<Date>,
  updated_at: Generated<Date>,    // kept by a trigger: any update sets it
}

// passages: an answer's passages (ChatPassage[], core/chats.ts), as JSON; [] for a reader's.
// error: why an answer stopped short.
export interface ConversationMessagesTable {
  id: Generated<string>,          // bigserial
  conversation_id: string,
  role: 'user' | 'assistant',
  content: string,
  passages: ColumnType<unknown, string | undefined, string>,
  model: string | null,
  prompt_tokens: number | null,
  completion_tokens: number | null,
  error: string | null,
  created_at: Generated<Date>,
}

// A reader's notes on pages of the library, and their folders (see
// core/notes.ts and migrations/0049_create_notes.ts). folder_id: null for none.
export interface NoteFoldersTable {
  id: Generated<string>,          // bigserial
  user_id: string,
  name: string,
  parent_id: string | null,       // the folder it's in; null at the top
  card_code: Generated<string>,   // its notes' card ids' (made from its name when not given)
  created_at: Generated<Date>,
  updated_at: Generated<Date>,    // kept by a trigger: any update sets it
}

export interface NotesTable {
  id: Generated<string>,          // bigserial
  user_id: string,
  folder_id: string | null,
  book_id: string | null,         // null for a Kindle clipping's not found in a book held
  page_number: number | null,
  printed_page_number: Generated<string>,
  quote: string,
  body: Generated<string>,
  title: Generated<string>,
  body_html: Generated<string>,   // cleaned (core/rich_text.ts)
  tags: Generated<string[]>,
  version: Generated<number>,     // counted up by a trigger on every change
  body_markdown: string | null,   // as written in a vault; null once written as HTML
  created_at: Generated<Date>,
  updated_at: Generated<Date>,    // kept by a trigger: any update sets it
  card_id: Generated<string>,     // given by a trigger when it's made ("THEO-14")
}

// The numbers of the cards given in each folder (and in none), and the
// notes printed as cards (see migrations/0058_note_cards.ts)
export interface NoteCardCountersTable {
  user_id: string,
  folder_id: string | null,
  next_number: number,
}

export interface NotePrintsTable {
  note_id: string,
  printed_at: Generated<Date>,
  content_hash: string,
}

// The notes and folders last changed, and personal tokens to sync notes with
// (see migrations/0054_note_sync.ts)
export interface NoteSyncChangesTable {
  seq: Generated<string>,         // bigserial
  user_id: string,
  kind: 'note' | 'folder',
  item_id: string,
  xid: Generated<string>,         // xid8: its transaction's
  deleted: Generated<boolean>,
}

export interface ApiTokensTable {
  id: Generated<string>,          // bigserial
  user_id: string,
  name: string,
  token_hash: string,             // SHA-256 (hex) of the token
  created_at: Generated<Date>,
  last_used_at: Date | null,
}

// Notes' images and files, and the Evernote notes imported and their imports
// (see migrations/0053_rich_notes.ts)
export interface NoteAssetsTable {
  id: Generated<string>,          // bigserial
  user_id: string,
  note_id: string,
  storage_key: string,
  content_type: string,
  size: number,
  file_name: Generated<string>,
  created_at: Generated<Date>,
}

export interface EvernoteNotesTable {
  id: Generated<string>,          // bigserial
  user_id: string,
  key: string,
  version: string,
  note_id: string | null,         // null once the reader deleted its note
  created_at: Generated<Date>,
  updated_at: Generated<Date>,
}

export interface EvernoteImportsTable {
  id: Generated<string>,          // bigserial
  user_id: string,
  folder_id: string | null,
  file_name: string,
  status: Generated<string>,      // 'running' | 'done' | 'failed'
  notes: Generated<number>,
  created: Generated<number>,
  updated: Generated<number>,
  unchanged: Generated<number>,
  deleted: Generated<number>,
  skipped_files: Generated<number>,
  error: string | null,
  created_at: Generated<Date>,
  updated_at: Generated<Date>,
}

// A reader's Kindle clippings, each kept as a note (see
// core/kindle_clippings.ts and migrations/0052_create_kindle_clippings.ts).
// note_id: null once the reader deleted its note.
export interface KindleClippingsTable {
  id: Generated<string>,          // bigserial
  user_id: string,
  key: string,
  kindle_title: string,
  kindle_author: Generated<string>,
  location_start: number | null,
  location_end: number | null,
  kindle_page: string | null,
  quote: Generated<string>,
  body: Generated<string>,
  added_at: Date | null,
  note_id: string | null,
  matched_by: string | null,      // 'title' | 'text'; null when not found
  created_at: Generated<Date>,
  updated_at: Generated<Date>,    // kept by a trigger: any update sets it
}

// Books readers suggest the library add (see core/book_suggestions.ts and
// migrations/0056_create_book_suggestions.ts)
export interface BookSuggestionsTable {
  id: Generated<string>,          // bigserial
  title: string,
  author: Generated<string>,
  url: Generated<string>,
  name: Generated<string>,
  email: Generated<string>,
  user_id: string | null,
  status: Generated<'new' | 'queued' | 'declined'>,
  created_at: Generated<Date>,
}

// Every request the web app makes of an LLM, what it sent, what came back and what it cost (see
// model/llm_requests.ts and migrations/0036_create_llm_requests.ts). cost: US dollars, as
// OpenRouter reports it, read back as a string (numeric).
export interface LlmRequestsTable {
  id: Generated<string>,          // bigserial
  source: string,
  user_id: string | null,
  context: ColumnType<unknown, string | undefined, string>,
  model: string,
  messages: ColumnType<unknown, string, string>,
  parameters: ColumnType<unknown, string | undefined, string>,
  response: string | null,
  status: 'ok' | 'error' | 'stopped',
  error: string | null,
  prompt_tokens: number | null,
  completion_tokens: number | null,
  reasoning_tokens: number | null,
  cached_tokens: number | null,
  cost: ColumnType<string | null, number | null, number | null>,
  generation_id: string | null,
  duration_ms: number,
  created_at: Generated<Date>,
}

// Categories, in groups ("Era", "Genre"), and the authors, books and journals
// in each; an LLM's sorting of them into a group's categories
// (category_classifications). migrations/0038_create_categories.ts
export type CategoryMemberKind = 'author' | 'book' | 'journal';

export interface CategoryGroupsTable {
  id: Generated<string>,          // bigserial
  name: string,
  description: string,            // shown to the LLM sorting things into it
  applies_to: CategoryMemberKind[],
  many: boolean,                  // whether one can be in several of its categories
  created_at: Generated<Date>,
  updated_at: Generated<Date>,    // kept by a trigger: any update sets it
}

export interface CategoriesTable {
  id: Generated<string>,          // bigserial
  group_id: string,
  parent_id: string | null,       // the category of its group it's under
  name: string,                   // its parent's once, ignoring case
  description: string,
  created_at: Generated<Date>,
  updated_at: Generated<Date>,    // kept by a trigger: any update sets it
}

// Who put it in the category: by hand, or an LLM
export type CategorySource = 'manual' | 'llm';

export interface AuthorCategoriesTable {
  author_id: string,
  category_id: string,
  source: Generated<CategorySource>,
  created_at: Generated<Date>,
}

export interface BookCategoriesTable {
  book_id: string,
  category_id: string,
  source: Generated<CategorySource>,
  created_at: Generated<Date>,
}

export interface JournalCategoriesTable {
  journal_id: string,
  category_id: string,
  source: Generated<CategorySource>,
  created_at: Generated<Date>,
}

export interface CategoryClassificationsTable {
  member_kind: CategoryMemberKind,
  member_id: string,              // the author's, book's or journal's id
  group_id: string,
  model: string,
  notes: string,                  // why the model chose what it did
  created_at: Generated<Date>,
}

// The pages of books readers open, each with an anonymous id of its visitor
// (see core/page_views.ts), and each day's salt for those ids, deleted after
// its day. migrations/0039_create_page_views.ts
export interface PageViewsTable {
  id: Generated<string>,          // bigserial
  book_id: string,
  page_number: number,
  visitor_id: string,
  signed_in: Generated<boolean>,
  viewed_at: Generated<Date>,
}

export interface AnalyticsSaltsTable {
  day: string,                    // "2026-11-28", UTC
  salt: string,
}

// Texts shown beside a book's own (its original, a translation, another
// version), in blocks on its pages, each beside a range of the book's blocks
// (see migrations/0040_create_parallel_texts.ts)
export type ParallelRelation = 'original' | 'translation' | 'version';

export interface ParallelTextsTable {
  id: Generated<string>,          // bigserial
  book_id: string,
  language: string,
  relation: ParallelRelation,
  title: string | null,
  translator: string | null,
  source: string,
  edition: string | null,
  url: string | null,
  license: string | null,
  attribution: string | null,
  created_at: Generated<Date>,
}

export interface ParallelBlocksTable {
  id: Generated<string>,          // bigserial
  parallel_text_id: string,
  page_number: number,
  position: number,
  html: string,
  from_position: number | null,   // the book's blocks (page_blocks.position) it stands beside
  to_position: number | null,
}

// The Latin dictionaries (see migrations/0042_create_latin_dictionary.ts)
export interface LatinWordsTable {
  id: string,                     // Wiktionary's: "amo:verb:1"
  key: string,
  summary: ColumnType<WordSummary, string, string>,   // JSON, written as text
  weight: Generated<number>,
}

export interface LatinFormsTable {
  form: string,
  word_id: string,
  analyses: ColumnType<string[][], string, string>,
}

export type LatinEntrySource = 'wiktionary' | 'lewis_short' | 'lexicon';

export interface LatinEntriesTable {
  id: Generated<string>,          // bigserial
  key: string,
  source: LatinEntrySource,
  entry: ColumnType<unknown, string, string>,
}

export interface LatinFormCellsTable {
  form: string,
  word_id: string | null,         // null: a form-of page's, its word by word_key and pos
  word_key: string,
  pos: string,
  tags: ColumnType<string[] | null, string | null, string | null>,
}

export interface Database {
  llm_requests: LlmRequestsTable,
  conversations: ConversationsTable,
  conversation_messages: ConversationMessagesTable,
  chat_flags: ChatFlagsTable,
  note_folders: NoteFoldersTable,
  notes: NotesTable,
  note_card_counters: NoteCardCountersTable,
  note_prints: NotePrintsTable,
  kindle_clippings: KindleClippingsTable,
  book_suggestions: BookSuggestionsTable,
  note_assets: NoteAssetsTable,
  evernote_notes: EvernoteNotesTable,
  evernote_imports: EvernoteImportsTable,
  note_sync_changes: NoteSyncChangesTable,
  api_tokens: ApiTokensTable,
  books: BooksTable,
  pages: PagesTable,
  page_blocks: PageBlocksTable,
  citations: CitationsTable,
  citation_groups: CitationGroupsTable,
  queued_book_imports: QueuedBookImportsTable,
  queued_book_ocr_claims: QueuedBookOcrClaimsTable,
  queued_book_milestones: QueuedBookMilestonesTable,
  footnote_extraction_insights: FootnoteExtractionInsightsTable,
  footnote_extraction_insight_keywords: FootnoteExtractionInsightKeywordsTable,
  page_cited_counts_cache: PageCitedCountsCacheTable,
  book_cited_counts_cache: BookCitedCountsCacheTable,
  page_citations_cache: PageCitationsCacheTable,
  book_pages_to_citations: BookPagesToCitationsTable,
  citations_book_pages: CitationsBookPagesTable,
  book_layouts: BookLayoutsTable,
  alternate_ids: AlternateIdsTable,
  copyright_status_check: CopyrightStatusCheckTable,
  book_part_names: BookPartNamesTable,
  authors: AuthorsTable,
  book_authors: BookAuthorsTable,
  alternate_author_names: AlternateAuthorNamesTable,
  alternate_book_names: AlternateBookNamesTable,
  journals: JournalsTable,
  journal_issues: JournalIssuesTable,
  collections: CollectionsTable,
  category_groups: CategoryGroupsTable,
  categories: CategoriesTable,
  author_categories: AuthorCategoriesTable,
  book_categories: BookCategoriesTable,
  journal_categories: JournalCategoriesTable,
  category_classifications: CategoryClassificationsTable,
  page_views: PageViewsTable,
  analytics_salts: AnalyticsSaltsTable,
  parallel_texts: ParallelTextsTable,
  parallel_blocks: ParallelBlocksTable,
  latin_words: LatinWordsTable,
  latin_forms: LatinFormsTable,
  latin_entries: LatinEntriesTable,
  latin_form_cells: LatinFormCellsTable,
  passages: PassagesTable,
  users: UsersTable,
}
