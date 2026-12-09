// Notes' images and files (see model/note_assets.ts and lib/asset_store.ts):
// keeping one for a note, opening one of a reader's, and deleting notes with
// the files no other note has.
import { Inject, Injectable, Logger } from '@nestjs/common';
import type { Kysely } from 'kysely';
import { assetStoreOf, type AssetOpening } from '../lib/asset_store.ts';
import { NoteAssetActions, NoteAssetQueries } from '../model/note_assets.ts';
import { NoteActions } from '../model/notes.ts';
import { assetUrl } from '../core/rich_text.ts';
import { sha256Of } from '../core/enex.ts';
import { DB } from './database.module.ts';
import type { Database } from './database.ts';

// A file type's extension, for its stored name
const EXTENSIONS: Record<string, string> = {
  'image/png':       '.png',
  'image/jpeg':      '.jpg',
  'image/gif':       '.gif',
  'image/webp':      '.webp',
  'application/pdf': '.pdf',
};

const logger = new Logger('NoteAssets');

@Injectable()
export class NoteAssetsService {
  private readonly store = assetStoreOf(process.env);

  constructor(@Inject(DB) private readonly db: Kysely<Database>) {}

  // Keep a file of a note (stored by its content, once however often kept);
  // its URL in the note's HTML
  async keep(
    db: Kysely<Database>, userId: string, noteId: string, data: Buffer, contentType: string,
    fileName: string,
  ): Promise<string> {
    const key = `notes/${ userId }/${ sha256Of(data) }${ EXTENSIONS[contentType] ?? '' }`;

    await this.store.put(key, data, contentType);
    const id = await NoteAssetActions.createAsset(db, {
      userId, noteId, key, contentType, size: data.length, fileName,
    });
    return assetUrl(id);
  }

  // How to open one of a reader's files, with its type and name; undefined
  // for one that isn't theirs
  async open(
    userId: string, id: string,
  ): Promise<(AssetOpening & { contentType: string, fileName: string }) | undefined> {
    const asset = await NoteAssetQueries.findAsset(this.db, userId, id);
    return asset === undefined
      ? undefined
      : { ...await this.store.open(asset.key, asset.contentType, asset.fileName), ...asset };
  }

  // One of a reader's files, its bytes, with its type and name; undefined for
  // one that isn't theirs
  async read(
    userId: string, id: string,
  ): Promise<{ data: Buffer, contentType: string, fileName: string } | undefined> {
    const asset = await NoteAssetQueries.findAsset(this.db, userId, id);
    return asset === undefined ? undefined : { data: await this.store.read(asset.key), ...asset };
  }

  // Delete the stored files no note has any more, of these (failing to, they
  // are only left behind)
  async prune(keys: string[]): Promise<void> {
    for (const key of await NoteAssetQueries.findUnusedKeys(this.db, keys)) {
      await this.store.delete(key).catch((e: unknown) => logger.warn(`Couldn't delete ${ key }: ${ String(e) }`));
    }
  }

  // Delete some of a reader's notes, and their files no other note has; how
  // many were deleted
  async deleteNotes(userId: string, noteIds: string[]): Promise<number> {
    const keys    = await NoteAssetQueries.findKeysOfNotes(this.db, userId, noteIds);
    const deleted = await NoteActions.deleteNotes(this.db, userId, noteIds);

    await this.prune(keys);
    return deleted;
  }
}
