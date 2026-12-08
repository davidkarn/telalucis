// A signed-in reader's notes on the books of the library, and their folders
// (see model/notes.ts): a note quotes text selected on a page, with what they
// wrote of it, in one of their folders or none. Signed out: 401; a note or
// folder of someone else's: 404.
import {
  BadRequestException, Body, Controller, Delete, Get, HttpCode, Inject, NotFoundException, Param,
  Patch, Post, Query, Req, UnauthorizedException,
} from '@nestjs/common';
import type { Kysely } from 'kysely';
import type { Request } from 'express';
import {
  folderNameOf, idOf, newNoteOf, noteChangeOf, noteIdsOf, notesFilterOf, notesMoveOf, notesShownOf,
} from '../core/notes.ts';
import { NoteActions, NoteQueries, type Made } from '../model/notes.ts';
import type { SessionUser } from '../model/users.ts';
import { KindleImportService } from './kindle_import.service.ts';
import { DB } from './database.module.ts';
import type { Database } from './database.ts';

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

// What was made, or why it wasn't: a page or folder that isn't there
const madeOrRefused = <T>(result: Made<T> | undefined, what: string): T => {
  if (result === undefined) {
    throw new NotFoundException(`No such ${ what }`);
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
  ) {}

  // ?folder=<id> for a folder's, ?folder=unfiled for those in none; all of them
  // without. ?q=<words>, ?title=, ?author=: only those with them (see
  // NotesFilter in core/notes.ts).
  @Get()
  async list(
    @Req() req: Request, @Query('folder') folder: unknown, @Query('q') q: unknown,
    @Query('title') title: unknown, @Query('author') author: unknown,
  ) {
    const userId = userIdOf(req);
    const shown  = notesShownOf(folder);

    if (shown === undefined) {
      throw new NotFoundException('No such folder');
    }
    else {
      return NoteQueries.findNotes(this.db, userId, shown, notesFilterOf({ q, title, author }));
    }
  }

  // The books the reader's notes are on, with how many each has
  @Get('books')
  async books(@Req() req: Request) {
    return { items: await NoteQueries.findNotesBooks(this.db, userIdOf(req)) };
  }

  // Move some of the reader's notes to a folder of theirs, or none
  @Post('move')
  @HttpCode(200)
  async move(@Req() req: Request, @Body() body: unknown) {
    const userId = userIdOf(req);
    const move   = checked(notesMoveOf(body));
    return { moved: madeOrRefused(await NoteActions.moveNotes(this.db, userId, move.noteIds, move.folderId), 'folder') };
  }

  // Delete some of the reader's notes
  @Post('delete')
  @HttpCode(200)
  async deleteMany(@Req() req: Request, @Body() body: unknown) {
    const userId = userIdOf(req);
    return { deleted: await NoteActions.deleteNotes(this.db, userId, checked(noteIdsOf(body)).noteIds) };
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
    if (!await NoteActions.deleteNote(this.db, userIdOf(req), idOrNotFound(id, 'note'))) {
      throw new NotFoundException('No such note');
    }
  }
}

@Controller('note-folders')
export class NoteFoldersController {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {}

  @Get()
  async list(@Req() req: Request) {
    return { items: await NoteQueries.findFolders(this.db, userIdOf(req)) };
  }

  @Post()
  async create(@Req() req: Request, @Body() body: unknown) {
    const userId = userIdOf(req);
    return NoteActions.createFolder(this.db, userId, checked(folderNameOf(body)).name);
  }

  @Patch(':folderId')
  async rename(@Req() req: Request, @Param('folderId') id: string, @Body() body: unknown) {
    const userId = userIdOf(req);
    const name   = checked(folderNameOf(body)).name;
    const folder = await NoteActions.renameFolder(this.db, userId, idOrNotFound(id, 'folder'), name);

    if (folder === undefined) {
      throw new NotFoundException('No such folder');
    }
    else {
      return folder;
    }
  }

  // Its notes are left in no folder
  @Delete(':folderId')
  @HttpCode(204)
  async delete(@Req() req: Request, @Param('folderId') id: string) {
    if (!await NoteActions.deleteFolder(this.db, userIdOf(req), idOrNotFound(id, 'folder'))) {
      throw new NotFoundException('No such folder');
    }
  }
}
