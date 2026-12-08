// Importing a reader's Evernote export (.enex) into their notes (see
// core/enex.ts and lib/enex_reader.ts): sent as a file, it's imported in the
// background, a note at a time, how it's going kept (evernote_imports) for
// the reader to ask. Each note is made a note of the app in a folder (the
// one chosen, else one named after the file): its title, its text as HTML
// (cleaned: core/rich_text.ts), its tags, its images and PDFs kept (see
// api/note_assets.service.ts). Importing the same file again makes nothing
// twice: a note changed in Evernote since changes its note, one unchanged is
// left alone, and one whose note was deleted isn't made again. An import
// stopped by the API stopping is marked failed (importing the file again
// finishes it).
import { Inject, Injectable, Logger, type OnModuleInit } from '@nestjs/common';
import type { Kysely } from 'kysely';
import { rm } from 'node:fs/promises';
import {
  enmlToHtml, evernoteKeyOf, evernoteStepOf, evernoteVersionOf, KEPT_FILE_TYPES, MAX_FILE_BYTES,
  md5Of, type EnexNote, type MediaPlace,
} from '../core/enex.ts';
import { cleanTags, MAX_TITLE_LENGTH } from '../core/notes.ts';
import { htmlText } from '../core/rich_text.ts';
import { readEnex } from '../lib/enex_reader.ts';
import { EvernoteActions, EvernoteQueries, type EvernoteImport, type ImportCounts } from '../model/evernote_notes.ts';
import { KindleClippingActions } from '../model/kindle_clippings.ts';
import { NoteAssetActions, NoteAssetQueries } from '../model/note_assets.ts';
import { DB } from './database.module.ts';
import type { Database } from './database.ts';
import { NoteAssetsService } from './note_assets.service.ts';

const logger = new Logger('EvernoteImport');

// The folder of an export's notes, when none is chosen: its file's name
// ("Reading.enex": "Reading")
export const folderNameOf = (fileName: string): string => {
  const name = fileName.replace(/\.enex$/i, '').replace(/\s+/g, ' ').trim().slice(0, 100);
  return name.length > 0 ? name : 'Evernote';
};

@Injectable()
export class EvernoteImportService implements OnModuleInit {
  constructor(
    @Inject(DB) private readonly db: Kysely<Database>,
    @Inject(NoteAssetsService) private readonly assets: NoteAssetsService,
  ) {}

  async onModuleInit() {
    await EvernoteActions.failInterrupted(this.db);
  }

  // Start importing the export at `file` (deleted once read) for a reader,
  // into a folder (null: one named after the file); the import, as begun
  async start(userId: string, file: string, fileName: string, folderId: string | null): Promise<EvernoteImport> {
    const folder = folderId ?? await KindleClippingActions.findOrCreateFolder(this.db, userId, folderNameOf(fileName));
    const begun  = await EvernoteActions.createImport(this.db, userId, folder, fileName);

    void this.run(begun.id, userId, file, folder);
    return begun;
  }

  private async run(importId: string, userId: string, file: string, folderId: string): Promise<void> {
    const counts: ImportCounts = { notes: 0, created: 0, updated: 0, unchanged: 0, deleted: 0, skippedFiles: 0 };

    try {
      for await (const note of readEnex(file)) {
        const { step, skippedFiles } = await this.importNote(userId, folderId, note);
        counts.notes                += 1;
        counts[step]                += 1;
        counts.skippedFiles         += skippedFiles;
        await EvernoteActions.updateImport(this.db, importId, counts);
      }
      await EvernoteActions.updateImport(this.db, importId, counts, 'done');
    }
    catch (e) {
      logger.error(`Import ${ importId } failed: ${ e instanceof Error ? e.stack : String(e) }`);
      await EvernoteActions.updateImport(this.db, importId, counts, 'failed', e instanceof Error ? e.message : String(e))
        .catch(() => undefined);
    }
    finally {
      await rm(file, { force: true });
    }
  }

  // Keep a note's files for its note: where each went, by its MD5 (as its
  // ENML refers to them), and how many weren't kept (of a type not kept, or
  // too big)
  private async keepFiles(
    db: Kysely<Database>, userId: string, noteId: string, note: EnexNote,
  ): Promise<{ media: Map<string, MediaPlace>, skipped: number }> {
    const media = new Map<string, MediaPlace>();
    let skipped = 0;

    for (const r of note.resources) {
      const kind = KEPT_FILE_TYPES[r.mime];

      if (kind === undefined || r.data.length > MAX_FILE_BYTES) {
        media.set(md5Of(r.data), { kept: false, fileName: r.fileName });
        skipped += 1;
      }
      else {
        const url = await this.assets.keep(db, userId, noteId, r.data, r.mime, r.fileName);
        media.set(md5Of(r.data), { kept: kind, url, fileName: r.fileName });
      }
    }

    return { media, skipped };
  }

  // Import a note: made, changed, left alone or not made again
  private async importNote(
    userId: string, folderId: string, note: EnexNote,
  ): Promise<{ step: 'created' | 'updated' | 'unchanged' | 'deleted', skippedFiles: number }> {
    const key     = evernoteKeyOf(note);
    const version = evernoteVersionOf(note);
    const stored  = await EvernoteQueries.findEvernote(this.db, userId, key);
    const step    = evernoteStepOf(stored, version);
    const title   = note.title.slice(0, MAX_TITLE_LENGTH);

    if (step === 'unchanged' || step === 'deleted') {
      return { step, skippedFiles: 0 };
    }
    else {
      let oldKeys: string[] = [];
      const skipped         = await this.db.transaction().execute(async(trx) => {
        const noteId = step === 'create'
          ? await EvernoteActions.createEvernoteNote(trx, userId, key, version, folderId, {
            title, body: '', bodyHtml: '', tags: cleanTags(note.tags), createdAt: note.created,
          })
          : stored!.noteId!;

        if (step === 'update') {
          oldKeys = await NoteAssetQueries.findKeysOfNotes(trx, userId, [noteId]);
          await NoteAssetActions.deleteAssetsOfNote(trx, noteId);
        }

        const files    = await this.keepFiles(trx, userId, noteId, note);
        const bodyHtml = enmlToHtml(note.content, files.media);
        // a note changed keeps the tags given it here too
        const tags = step === 'update'
          ? cleanTags([...await EvernoteQueries.findTagsOfNote(trx, noteId), ...note.tags])
          : undefined;

        await EvernoteActions.updateImportedNote(trx, noteId, {
          title, bodyHtml, body: htmlText(bodyHtml), ...(tags === undefined ? {} : { tags }),
        });
        if (stored !== undefined) {
          await EvernoteActions.setVersion(trx, stored.id, version);
        }
        return files.skipped;
      });

      await this.assets.prune(oldKeys);
      return { step: step === 'create' ? 'created' : 'updated', skippedFiles: skipped };
    }
  }
}
