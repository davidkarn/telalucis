// A signed-in reader's notes on the books of the library, and their folders
// (see model/notes.ts): a note quotes text selected on a page, with what they
// wrote of it (formatted: core/rich_text.ts), a title and tags, in one of
// their folders or none; their images and files (api/note_assets.service.ts);
// and imports of Kindle clippings and Evernote exports. Signed out: 401; a
// note, folder, file or import of someone else's: 404.
import { tmpdir } from 'node:os';
import path from 'node:path';
import {
  BadRequestException, Body, ConflictException, Controller, Delete, Get, HttpCode, Inject, NotFoundException, Param,
  Patch, Post, Query, Req, Res, UnauthorizedException, UploadedFile, UseGuards, UseInterceptors,
} from '@nestjs/common';
import { FileInterceptor } from '@nestjs/platform-express';
import type { Kysely } from 'kysely';
import type { Request, Response } from 'express';
import { dispositionOf } from '../lib/asset_store.ts';
import { EvernoteQueries } from '../model/evernote_notes.ts';
import { EvernoteImportService } from './evernote_import.service.ts';
import { NoteAssetsService } from './note_assets.service.ts';
import { SignedInGuard } from './signed_in.guard.ts';
import {
  idOf, newNoteOf, noteChangeOf, noteIdsOf, notesFilterOf, notesMoveOf, notesShownOf,
} from '../core/notes.ts';
import {
  ancestorIds, folderChangeOf, MAX_FOLDER_DEPTH, newFolderOf, splitPlan,
} from '../core/note_folders.ts';
import type { FolderMade } from '../model/notes.ts';
import { NoteActions, NoteQueries, type Made } from '../model/notes.ts';
import { NoteSyncQueries } from '../model/note_sync.ts';
import { syncCursorOf, syncCursorText, syncPageOf } from '../core/note_sync.ts';
import { fileNameOf, fileTypeOf, MAX_FILE_BYTES } from '../core/note_files.ts';
import { assetIdOf } from '../core/rich_text.ts';
import type { SessionUser } from '../model/users.ts';
import { KindleImportService } from './kindle_import.service.ts';
import { DB } from './database.module.ts';
import type { Database } from './database.ts';

// The largest Evernote export taken (its files are in it)
const MAX_ENEX_BYTES = 500 * 1024 * 1024;

// The signed-in reader's id; 401 when signed out
const userIdOf = (req: Request): string => {
  // passport's req.user, as api/sessions.ts declares it
  const user = req.user as SessionUser | null | undefined;

  if (user === undefined || user === null) {
    throw new UnauthorizedException('Sign in to keep notes');
  }
  else {
    return user.id;
  }
};

const idOrNotFound = (raw: unknown, what: string): string => {
  const id = idOf(raw);

  if (id === undefined) {
    throw new NotFoundException(`No such ${ what }`);
  }
  else {
    return id;
  }
};

const checked = <T>(value: T | { error: string }): T => {
  if (typeof value === 'object' && value !== null && 'error' in value) {
    throw new BadRequestException(value.error);
  }
  else {
    return value as T;
  }
};

// What was made, or why it wasn't: a page or folder that isn't there, or a
// note changed since (409, with the note as it is now)
const madeOrRefused = <T>(result: Made<T> | undefined, what: string): T => {
  if (result === undefined) {
    throw new NotFoundException(`No such ${ what }`);
  }
  else if ('refused' in result && result.refused === 'conflict') {
    throw new ConflictException({
      statusCode: 409, message: 'The note was changed since that version', note: result.note,
    });
  }
  else if ('refused' in result) {
    throw new BadRequestException(result.refused === 'no-page' ? 'No such page' : 'No such folder');
  }
  else {
    return result.made;
  }
};

@Controller('notes')
export class NotesController {
  constructor(
    @Inject(DB) private readonly db: Kysely<Database>,
    @Inject(KindleImportService) private readonly kindle: KindleImportService,
    @Inject(EvernoteImportService) private readonly evernote: EvernoteImportService,
    @Inject(NoteAssetsService) private readonly assets: NoteAssetsService,
  ) {}

  // ?folder=<id> for a folder's (with &nested=1, those of the folders in it
  // too), ?folder=unfiled for those in none; all of them without.
  // ?q=<words>, ?title=, ?author=: only those with them; ?after=<date or
  // time>: made then or after; ?unprinted=1: never printed as cards, or
  // changed since (see NotesFilter in core/notes.ts).
  @Get()
  async list(
    @Req() req: Request, @Query('folder') folder: unknown, @Query('nested') nested: unknown,
    @Query('q') q: unknown, @Query('title') title: unknown, @Query('author') author: unknown,
    @Query('tag') tag: unknown, @Query('after') after: unknown, @Query('unprinted') unprinted: unknown,
  ) {
    const userId = userIdOf(req);
    const shown  = notesShownOf(folder, nested);

    if (shown === undefined) {
      throw new NotFoundException('No such folder');
    }
    else {
      return NoteQueries.findNotes(this.db, userId, shown, notesFilterOf({ q, title, author, tag, after, unprinted }));
    }
  }

  // What of the reader's notes and folders changed after ?cursor= (from the
  // start without), at most ?limit= of them (see core/note_sync.ts): to sync
  // them with an app of theirs; ask again from the cursor given while
  // there are more
  @Get('changes')
  async changes(@Req() req: Request, @Query('cursor') cursor: unknown, @Query('limit') limit: unknown) {
    const userId = userIdOf(req);
    const since  = syncCursorOf(cursor);

    if (since === undefined) {
      throw new BadRequestException('Not a cursor');
    }
    else {
      const found = await NoteSyncQueries.findChanges(this.db, userId, since, syncPageOf(limit));
      return { ...found, cursor: syncCursorText(found.cursor) };
    }
  }

  // The reader's notes on a page of a book (?book=<id>&page=<number>), the
  // earliest first: to show beside it, their quotes marked on it
  @Get('on-page')
  async onPage(@Req() req: Request, @Query('book') book: unknown, @Query('page') page: unknown) {
    const userId     = userIdOf(req);
    const pageNumber = typeof page === 'string' && /^\d{1,9}$/.test(page) ? Number(page) : undefined;

    if (typeof book !== 'string' || book.length === 0 || book.length > 200 || pageNumber === undefined) {
      throw new BadRequestException('Give a book (?book=) and a page (?page=)');
    }
    else {
      return { items: await NoteQueries.findPageNotes(this.db, userId, book, pageNumber) };
    }
  }

  // The books the reader's notes are on, with how many each has
  @Get('books')
  async books(@Req() req: Request) {
    return { items: await NoteQueries.findNotesBooks(this.db, userIdOf(req)) };
  }

  // The tags of the reader's notes, with how many notes have each
  @Get('tags')
  async tags(@Req() req: Request) {
    return { items: await NoteQueries.findTags(this.db, userIdOf(req)) };
  }

  // One of the reader's notes' images or files: a link to it signed for a
  // few minutes (Spaces), or the file (see lib/asset_store.ts); with
  // ?direct=1, the file itself (for an app syncing notes, whose token a
  // signed link would refuse). Sent as what it was kept as (an image or
  // PDF), never sniffed as anything else.
  @Get('assets/:assetId')
  async asset(
    @Req() req: Request, @Param('assetId') id: string, @Query('direct') direct: unknown, @Res() res: Response,
  ) {
    const userId  = userIdOf(req);
    const assetId = idOrNotFound(id, 'file');
    const headers = (contentType: string, fileName: string) => ({
      'Content-Type':            contentType,
      'Content-Disposition':     dispositionOf(contentType, fileName),
      'X-Content-Type-Options':  'nosniff',
      'Content-Security-Policy': "default-src 'none'; sandbox",
      'Cache-Control':           'private, max-age=3600',
    });

    if (direct === '1') {
      const file = await this.assets.read(userId, assetId);
      if (file === undefined) {
        throw new NotFoundException('No such file');
      }
      else {
        res.set(headers(file.contentType, file.fileName)).send(file.data);
      }
      return;
    }

    const opened = await this.assets.open(userId, assetId);

    if (opened === undefined) {
      throw new NotFoundException('No such file');
    }
    else if ('redirect' in opened) {
      res.set('Cache-Control', 'private, max-age=240').redirect(302, opened.redirect);
    }
    else {
      res.sendFile(opened.file, { headers: headers(opened.contentType, opened.fileName) });
    }
  }

  // An Evernote export (.enex), sent as the multipart form's "file", imported
  // in the background (see api/evernote_import.service.ts) into a folder of
  // theirs (?folder=<id>), else one named after the file; 202, with the
  // import, to ask how it's going
  @Post('evernote-import')
  @HttpCode(202)
  @UseGuards(SignedInGuard)
  @UseInterceptors(FileInterceptor('file', {
    dest:   path.join(tmpdir(), 'tela-lucis-evernote'),
    limits: { fileSize: MAX_ENEX_BYTES, files: 1 },
  }))
  async importEvernote(
    @Req() req: Request, @UploadedFile() file: { path: string, originalname: string } | undefined, @Query('folder') folder: unknown,
  ) {
    const userId   = userIdOf(req);
    const folderId = folder === undefined || folder === '' ? null : idOrNotFound(folder, 'folder');

    if (file === undefined) {
      throw new BadRequestException('Send an .enex file as "file"');
    }
    else if (folderId !== null && !await NoteQueries.ownsFolder(this.db, userId, folderId)) {
      throw new NotFoundException('No such folder');
    }
    else {
      return this.evernote.start(userId, file.path, file.originalname, folderId);
    }
  }

  // How one of the reader's Evernote imports is going, or how it ended
  @Get('evernote-imports/:importId')
  async evernoteImport(@Req() req: Request, @Param('importId') id: string) {
    const found = await EvernoteQueries.findImport(this.db, userIdOf(req), idOrNotFound(id, 'import'));

    if (found === undefined) {
      throw new NotFoundException('No such import');
    }
    else {
      return found;
    }
  }

  // An image or PDF for one of the reader's notes, sent as the multipart
  // form's "file" (its type told by its content): its id and URL, to put in
  // the note's text
  @Post(':noteId/assets')
  @UseInterceptors(FileInterceptor('file', { limits: { fileSize: MAX_FILE_BYTES, files: 1 } }))
  async addAsset(
    @Req() req: Request, @Param('noteId') id: string,
    @UploadedFile() file: { buffer: Buffer, originalname: string } | undefined,
  ) {
    const userId = userIdOf(req);
    const noteId = idOrNotFound(id, 'note');
    const type   = file === undefined ? undefined : fileTypeOf(file.buffer);

    if (file === undefined) {
      throw new BadRequestException('Send the file as "file"');
    }
    else if (type === undefined) {
      throw new BadRequestException('Only PNG, JPEG, GIF and WebP images and PDFs can be added');
    }
    else if (await NoteQueries.findNote(this.db, userId, noteId) === undefined) {
      throw new NotFoundException('No such note');
    }
    else {
      const url = await this.assets.keep(this.db, userId, noteId, file.buffer, type, fileNameOf(file.originalname));
      return { id: assetIdOf(url), url, contentType: type };
    }
  }

  // Move some of the reader's notes to a folder of theirs, or none
  @Post('move')
  @HttpCode(200)
  async move(@Req() req: Request, @Body() body: unknown) {
    const userId = userIdOf(req);
    const move   = checked(notesMoveOf(body));
    return { moved: madeOrRefused(await NoteActions.moveNotes(this.db, userId, move.noteIds, move.folderId), 'folder') };
  }

  // Mark some of the reader's notes printed as cards, as they are now (see
  // migrations/0058_note_cards.ts)
  @Post('printed')
  @HttpCode(200)
  async printed(@Req() req: Request, @Body() body: unknown) {
    const userId = userIdOf(req);
    return { printed: await NoteActions.markPrinted(this.db, userId, checked(noteIdsOf(body)).noteIds) };
  }

  // Delete some of the reader's notes
  @Post('delete')
  @HttpCode(200)
  async deleteMany(@Req() req: Request, @Body() body: unknown) {
    const userId = userIdOf(req);
    return { deleted: await this.assets.deleteNotes(userId, checked(noteIdsOf(body)).noteIds) };
  }

  @Post()
  async create(@Req() req: Request, @Body() body: unknown) {
    const userId = userIdOf(req);
    return madeOrRefused(await NoteActions.createNote(this.db, userId, checked(newNoteOf(body))), 'page');
  }

  // A Kindle's "My Clippings.txt", sent as text/plain, synced into the
  // reader's notes (see api/kindle_import.service.ts): those made go in the
  // folder ?folder=<id>, else their folder "Kindle"
  @Post('kindle-import')
  @HttpCode(200)
  async importKindle(@Req() req: Request, @Body() body: unknown, @Query('folder') folder: unknown) {
    const userId   = userIdOf(req);
    const folderId = folder === undefined || folder === '' ? null : idOrNotFound(folder, 'folder');

    if (typeof body !== 'string' || body.trim().length === 0) {
      throw new BadRequestException('Send the clippings file as text/plain');
    }
    else if (folderId !== null && !(await NoteQueries.findFolders(this.db, userId)).some((f) => f.id === folderId)) {
      throw new NotFoundException('No such folder');
    }
    else {
      return this.kindle.importClippings(userId, body, folderId);
    }
  }

  // Look again for the pages of the reader's Kindle notes on no book
  @Post('kindle-rematch')
  @HttpCode(200)
  async rematchKindle(@Req() req: Request) {
    return this.kindle.rematch(userIdOf(req));
  }

  @Patch(':noteId')
  async update(@Req() req: Request, @Param('noteId') id: string, @Body() body: unknown) {
    const userId = userIdOf(req);
    const change = checked(noteChangeOf(body));
    return madeOrRefused(await NoteActions.updateNote(this.db, userId, idOrNotFound(id, 'note'), change), 'note');
  }

  @Delete(':noteId')
  @HttpCode(204)
  async delete(@Req() req: Request, @Param('noteId') id: string) {
    if (await this.assets.deleteNotes(userIdOf(req), [idOrNotFound(id, 'note')]) === 0) {
      throw new NotFoundException('No such note');
    }
  }
}

// A folder made or changed, or why it wasn't (400)
const folderOrRefused = (result: FolderMade | undefined) => {
  if (result === undefined) {
    throw new NotFoundException('No such folder');
  }
  else if ('refused' in result) {
    throw new BadRequestException(result.refused);
  }
  else {
    return result.made;
  }
};

// The least notes of a book a split makes a folder for, as asked (?min= or
// { minNotes }): 1 by default
const minNotesOf = (raw: unknown): number => {
  const n = typeof raw === 'number' ? raw : typeof raw === 'string' ? Number(raw) : 1;
  return Number.isSafeInteger(n) && n >= 1 && n <= 1000 ? n : 1;
};

@Controller('note-folders')
export class NoteFoldersController {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {}

  // The reader's folders, each with the folder it's in (see core/note_folders.ts)
  @Get()
  async list(@Req() req: Request) {
    return { items: await NoteQueries.findFolders(this.db, userIdOf(req)) };
  }

  // A folder made, at the top or in one of the reader's ({ name, parentId })
  @Post()
  async create(@Req() req: Request, @Body() body: unknown) {
    const userId = userIdOf(req);
    const folder = checked(newFolderOf(body));
    return folderOrRefused(await NoteActions.createFolder(this.db, userId, folder.name, folder.parentId));
  }

  // A folder renamed, or moved into another (parentId; null: to the top)
  @Patch(':folderId')
  async update(@Req() req: Request, @Param('folderId') id: string, @Body() body: unknown) {
    const userId = userIdOf(req);
    const change = checked(folderChangeOf(body));
    return folderOrRefused(await NoteActions.updateFolder(this.db, userId, idOrNotFound(id, 'folder'), change));
  }

  // What it held (its notes and folders) is moved up into the folder it's in
  @Delete(':folderId')
  @HttpCode(204)
  async delete(@Req() req: Request, @Param('folderId') id: string) {
    if (!await NoteActions.deleteFolder(this.db, userIdOf(req), idOrNotFound(id, 'folder'))) {
      throw new NotFoundException('No such folder');
    }
  }

  // What splitting a folder by book would do (?min=: the least notes of a
  // book that make a folder): the folders its notes would go into, and the
  // notes left in it
  @Get(':folderId/split-by-book')
  async splitPreview(@Req() req: Request, @Param('folderId') id: string, @Query('min') min: unknown) {
    const { plan } = await this.splitPlanOf(userIdOf(req), idOrNotFound(id, 'folder'), minNotesOf(min));
    return {
      folders: plan.folders.map((f) => ({ name: f.name, existing: f.folderId !== null, noteCount: f.noteIds.length })),
      moved:   plan.folders.reduce((n, f) => n + f.noteIds.length, 0),
      left:    plan.left.length,
    };
  }

  // Split a folder by book ({ minNotes }): a folder in it for each book of
  // its notes, named for the book (those of that name already in it used
  // again), each note moved into its book's
  @Post(':folderId/split-by-book')
  @HttpCode(200)
  async split(@Req() req: Request, @Param('folderId') id: string, @Body() body: unknown) {
    const userId   = userIdOf(req);
    const folderId = idOrNotFound(id, 'folder');
    const minNotes = minNotesOf((typeof body === 'object' && body !== null ? body as Record<string, unknown> : {})['minNotes']);
    const { plan } = await this.splitPlanOf(userId, folderId, minNotes);
    return { ...await NoteActions.splitFolder(this.db, userId, folderId, plan), left: plan.left.length };
  }

  // The folders in a folder merged into it: their notes moved into it, and
  // they deleted
  @Post(':folderId/merge-subfolders')
  @HttpCode(200)
  async merge(@Req() req: Request, @Param('folderId') id: string) {
    const userId   = userIdOf(req);
    const folderId = idOrNotFound(id, 'folder');

    if (!await NoteQueries.ownsFolder(this.db, userId, folderId)) {
      throw new NotFoundException('No such folder');
    }
    else {
      return NoteActions.mergeSubfolders(this.db, userId, folderId);
    }
  }

  private async splitPlanOf(userId: string, folderId: string, minNotes: number) {
    const folders = (await NoteQueries.findFolders(this.db, userId)).map((f) => ({ id: f.id, name: f.name, parentId: f.parentId }));

    if (!folders.some((f) => f.id === folderId)) {
      throw new NotFoundException('No such folder');
    }
    else if (ancestorIds(folders, folderId).length + 2 > MAX_FOLDER_DEPTH) {
      throw new BadRequestException(`Folders can go at most ${ MAX_FOLDER_DEPTH } deep: this one has no room for more in it`);
    }
    else {
      const notes = await NoteQueries.findFolderNotesBooks(this.db, userId, folderId);
      return { plan: splitPlan(notes, folders.filter((f) => f.parentId === folderId), minNotes) };
    }
  }
}
