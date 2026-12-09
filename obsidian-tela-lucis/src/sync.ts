// A sync of the reader's notes with the vault: what changed on the site
// since the last (GET /notes/changes) and what changed in the vault, each
// note's step decided (core/reconcile.ts) and done. Notes are files under
// the root folder, in a folder for each of the site's; their images and PDFs
// in its _files; copies of notes changed on both sides that couldn't be
// merged in its _conflicts. A change the site refuses as made from an old
// version (another changed it meanwhile) is merged in a second round.
import { App, normalizePath, parseYaml, TFile, TFolder } from 'obsidian';
import { ApiError, type NoteChange, type TelaLucisApi } from './api.ts';
import { hashOf } from './core/hash.ts';
import { assetIdsIn, embedsIn, EXTENSIONS, toApiLinks, toVaultLinks, withEmbedSent } from './core/links.ts';
import { mergeTexts } from './core/merge.ts';
import { ID_KEY, noteFileText, parseNoteFile, VERSION_KEY, type NoteFile } from './core/note_file.ts';
import { folderAt, folderDirs, noteBaseName, notePath, placeOf, safeFileName } from './core/paths.ts';
import { stepOf, type Step } from './core/reconcile.ts';
import type { ServerNote, SyncedNote, SyncState } from './core/types.ts';
import { CONFLICTS_DIR, FILES_DIR, type Settings } from './settings.ts';

// The most notes deleted on the site in a sync, unless asked for more
export const MAX_DELETES = 10;

export type SyncReport = {
  received: number, sent: number, created: number, deletedHere: number, deletedThere: number,
  merged: number, conflicts: number, deletesHeldBack: number, errors: string[],
};

type VaultNote = { file: TFile, content: string, parsed: NoteFile };

const baseNameOf = (path: string): string => path.slice(path.lastIndexOf('/') + 1).replace(/\.md$/, '');
const dirOf      = (path: string): string => path.slice(0, Math.max(path.lastIndexOf('/'), 0));

const sameTags = (a: string[], b: string[]) => (
  a.length === b.length && a.every((t, i) => t.toLowerCase() === b[i]?.toLowerCase())
);

export class Syncer {
  private readonly report: SyncReport = {
    received:        0,
    sent:            0,
    created:         0,
    deletedHere:     0,
    deletedThere:    0,
    merged:          0,
    conflicts:       0,
    deletesHeldBack: 0,
    errors:          [],
  };

  // whether a change was refused as made from an old version (merged next round)
  private refused = false;

  constructor(
    private readonly app: App,
    private readonly api: TelaLucisApi,
    private readonly settings: Settings,
    private readonly state: SyncState,
    // whether to delete on the site more than MAX_DELETES notes
    private readonly manyDeletes: boolean,
  ) {}

  private get root(): string {
    return normalizePath(this.settings.root);
  }

  private get filesPath(): string {
    return `${ this.root }/${ FILES_DIR }`;
  }

  async run(): Promise<SyncReport> {
    await this.round();
    if (this.refused) {
      this.refused = false;
      await this.round();
    }
    await this.removeEmptyFolders();
    return this.report;
  }

  private fail(what: string, e: unknown) {
    this.report.errors.push(`${ what }: ${ e instanceof Error ? e.message : String(e) }`);
  }

  private async round(): Promise<void> {
    const pulled = await this.pull();
    const vault  = await this.scan();
    const ids    = new Set([
      ...Object.keys(this.state.notes), ...pulled.notes.keys(), ...pulled.deleted, ...vault.byId.keys(),
    ]);
    const steps  = [...ids].map((id) => {
      const server = pulled.deleted.has(id) ? 'deleted' as const : pulled.notes.get(id);
      const step   = stepOf({
        synced:   this.state.notes[id],
        fileHash: this.fileHashOf(id, vault.byId.get(id)),
        server,
        sending:  this.settings.sending,
      });
      return { id, step, server };
    });
    const deletes = steps.filter((s) => s.step === 'delete').length;
    const allowed = this.settings.deleting && (deletes <= MAX_DELETES || this.manyDeletes);
    let failed    = false;

    for (const { id, step, server } of steps) {
      try {
        await this.take(step, id, server === 'deleted' ? undefined : server, vault.byId.get(id), allowed);
      }
      catch (e) {
        failed = true;
        this.fail(`Note ${ id }`, e);
      }
    }

    if (this.settings.sending) {
      for (const note of vault.unsynced) {
        await this.create(note).catch((e: unknown) => this.fail(note.file.path, e));
      }
    }
    // (a note not done is asked for again next time)
    if (!failed) {
      this.state.cursor = pulled.cursor;
    }
  }

  // A note's file's hash, as compared with the one synced: changed too when
  // the file was renamed or moved (its title or folder changed); undefined
  // for none
  private fileHashOf(id: string, here: VaultNote | undefined): string | undefined {
    const synced = this.state.notes[id];
    const hash   = here === undefined ? undefined : hashOf(here.content);

    return here === undefined || synced === undefined || here.file.path === synced.path
      ? hash
      : `${ hash }, moved`;
  }

  // What changed on the site since the cursor: its notes as they are now,
  // and those deleted; its folders kept (renamed ones' folders renamed here)
  private async pull(): Promise<{ notes: Map<string, ServerNote>, deleted: Set<string>, cursor: string }> {
    const notes   = new Map<string, ServerNote>();
    const deleted = new Set<string>();
    let cursor    = this.state.cursor;

    for (;;) {
      const page = await this.api.changes(cursor);

      // (each folder's place here before, to move those renamed or moved)
      const before = new Map(Object.keys(this.state.folders).map((id) => [id, folderDirs(this.state.folders, id).join('/')]));
      page.folders.forEach((f) => {
        this.state.folders[f.id] = { name: f.name, parentId: f.parentId };
      });
      page.deletedFolderIds.forEach((id) => delete this.state.folders[id]);
      // (the shallowest first: those in it move with it)
      const moved = page.folders
        .map((f) => ({ from: before.get(f.id), to: folderDirs(this.state.folders, f.id).join('/') }))
        .filter((m): m is { from: string, to: string } => m.from !== undefined && m.from !== m.to)
        .sort((a, b) => a.from.split('/').length - b.from.split('/').length);
      for (const m of moved) {
        await this.moveFolder(m.from, m.to);
      }
      page.notes.forEach((n) => {
        notes.set(n.id, n);
        deleted.delete(n.id);
      });
      page.deletedNoteIds.forEach((id) => {
        deleted.add(id);
        notes.delete(id);
      });
      cursor = page.cursor;
      if (!page.more) {
        break;
      }
    }
    return { notes, deleted, cursor };
  }

  // The vault's notes under the root, by their ids; those without one (or
  // with one another file has too), not synced yet
  private async scan(): Promise<{ byId: Map<string, VaultNote>, unsynced: VaultNote[] }> {
    const byId                  = new Map<string, VaultNote>();
    const unsynced: VaultNote[] = [];
    const files                 = this.app.vault.getMarkdownFiles().filter((f) => (
      placeOf(f.path, this.root, FILES_DIR) !== undefined && !f.path.startsWith(`${ this.root }/${ CONFLICTS_DIR }/`)
    ));

    for (const file of files) {
      const content = await this.app.vault.read(file);
      const parsed  = parseNoteFile(content, parseYaml);
      const id      = parsed.id;
      const other   = id === undefined ? undefined : byId.get(id);

      if (id === undefined) {
        unsynced.push({ file, content, parsed });
      }
      else if (other !== undefined) {
        // the copy: the one not where the note was synced to
        const copy = other.file.path === this.state.notes[id]?.path ? { file, content, parsed } : other;
        unsynced.push(copy);
        byId.set(id, copy === other ? { file, content, parsed } : other);
      }
      else {
        byId.set(id, { file, content, parsed });
      }
    }
    return { byId, unsynced };
  }

  private async take(
    step: Step, id: string, server: ServerNote | undefined, here: VaultNote | undefined, deleting: boolean,
  ): Promise<void> {
    const synced = this.state.notes[id];

    switch (step) {
    case 'nothing':
      return;
    case 'write':
      await this.write(server!, here?.file);
      this.report.received++;
      return;
    case 'send':
      await this.send(id, here!, synced!, synced!.version, here!.parsed.text, here!.parsed.tags);
      return;
    case 'merge':
      await this.merge(id, here!, synced!, server!);
      return;
    case 'keepBoth':
      await this.keepBoth(here!, server!);
      return;
    case 'trash':
      await this.app.fileManager.trashFile(here!.file);
      delete this.state.notes[id];
      this.report.deletedHere++;
      return;
    case 'unlink':
      await this.app.fileManager.processFrontMatter(here!.file, (fm: Record<string, unknown>) => {
        delete fm[ID_KEY];
        delete fm[VERSION_KEY];
      });
      delete this.state.notes[id];
      return;
    case 'delete':
      if (deleting) {
        await this.api.deleteNote(id);
        delete this.state.notes[id];
        this.report.deletedThere++;
      }
      else {
        this.report.deletesHeldBack++;
      }
      return;
    case 'forget':
      delete this.state.notes[id];
      return;
    }
  }

  // A note's link to its page on the site; null for a note on no book
  private linkOf(note: ServerNote): string | null {
    return note.bookId === null || note.pageNumber === null
      ? null
      : `${ this.settings.site.replace(/\/+$/, '') }/books/${ encodeURIComponent(note.bookId) }/pages/${ note.pageNumber }`;
  }

  // The site's text of a note, its files fetched into the vault
  private async vaultText(note: ServerNote): Promise<string> {
    for (const assetId of assetIdsIn(note.markdown)) {
      if (this.state.files[assetId] === undefined) {
        try {
          const got = await this.api.file(assetId);
          await this.keepFile(assetId, got.contentType, got.data);
        }
        catch (e) {
          this.fail(`File ${ assetId }`, e);
        }
      }
    }
    return toVaultLinks(note.markdown, this.filesPath, this.state.files);
  }

  private async keepFile(assetId: string, contentType: string, data: ArrayBuffer): Promise<void> {
    const ext  = EXTENSIONS[contentType] ?? 'bin';
    const path = `${ this.filesPath }/${ assetId }.${ ext }`;

    await this.ensureFolder(this.filesPath);
    if (this.app.vault.getAbstractFileByPath(path) === null) {
      await this.app.vault.createBinary(path, data);
    }
    this.state.files[assetId] = ext;
  }

  private async ensureFolder(path: string): Promise<void> {
    if (path.length > 0 && this.app.vault.getAbstractFileByPath(path) === null) {
      await this.app.vault.createFolder(path).catch(() => undefined);
    }
  }

  // Where a note's file goes: in its folder, named for its title (else as it
  // was, or for its first words), another's file there not taken
  private pathOf(note: ServerNote, file: TFile | undefined): string {
    const synced = this.state.notes[note.id];
    const dirs   = folderDirs(this.state.folders, note.folderId);
    const base   = note.title.length > 0
      ? safeFileName(note.title) || noteBaseName(note)
      : synced === undefined ? noteBaseName(note) : baseNameOf(synced.path);
    const path   = normalizePath(notePath(this.root, dirs, base));
    const there  = this.app.vault.getAbstractFileByPath(path);

    return there === null || there === file || (file !== undefined && there.path === file.path)
      ? path
      : normalizePath(notePath(this.root, dirs, `${ base } (${ note.id })`));
  }

  // Write a note's file as the site has it (text: as the vault has it)
  private async write(note: ServerNote, file: TFile | undefined, text?: string): Promise<void> {
    const vaultText = text ?? await this.vaultText(note);
    const content   = noteFileText(note, vaultText, this.linkOf(note));
    const path      = this.pathOf(note, file);
    let target      = file;

    await this.ensureFolder(dirOf(path));
    if (target === undefined) {
      target = await this.app.vault.create(path, content);
    }
    else {
      if (target.path !== path) {
        await this.app.fileManager.renameFile(target, path);
      }
      await this.app.vault.process(target, (current) => (current === content ? current : content));
    }
    this.state.notes[note.id] = { path: target.path, version: note.version, hash: hashOf(content), base: vaultText };
  }

  // The site's folder a file's folders here are (those it hasn't, made)
  private async folderIdOf(folderPath: string[]): Promise<string | null> {
    const at     = folderAt(this.state.folders, folderPath);
    let parentId = at.parentId;

    for (const name of at.missing) {
      const made                  = await this.api.createFolder(name, parentId);
      this.state.folders[made.id] = { name: made.name, parentId: made.parentId };
      parentId                    = made.id;
    }
    return parentId;
  }

  // Text as the site has it: links to files kept as the site's, and the
  // files the reader embedded added to the note
  private async siteText(noteId: string, text: string, from: TFile): Promise<string> {
    let markdown = toApiLinks(text, FILES_DIR);

    for (const embed of embedsIn(markdown)) {
      const file = this.app.metadataCache.getFirstLinkpathDest(embed.link, from.path);
      if (file !== null) {
        try {
          const data  = await this.app.vault.readBinary(file);
          const added = await this.api.addFile(noteId, file.name, data);
          await this.keepFile(added.id, added.contentType, data);
          markdown = withEmbedSent(markdown, embed, added.id);
        }
        catch (e) {
          this.fail(`${ from.path }: ${ embed.link }`, e);
        }
      }
    }
    return markdown;
  }

  // Send a note's text (as the vault has it), tags, and, when its file was
  // renamed or moved, its title and folder, as changed from a version
  private async send(
    id: string, here: VaultNote, synced: SyncedNote, baseVersion: number, text: string, tags: string[],
  ): Promise<void> {
    const place              = placeOf(here.file.path, this.root, FILES_DIR)!;
    const before             = placeOf(synced.path, this.root, FILES_DIR);
    const markdown           = await this.siteText(id, text, here.file);
    const change: NoteChange = {
      markdown,
      tags,
      baseVersion,
      ...(place.baseName !== before?.baseName ? { title: place.baseName.replace(/ \(\d+\)$/, '') } : {}),
      ...(place.folderPath.join('/') !== before?.folderPath.join('/')
        ? { folderId: await this.folderIdOf(place.folderPath) }
        : {}),
    };

    try {
      const note = { ...await this.api.updateNote(id, change), markdown };
      await this.write(note, here.file, toVaultLinks(markdown, this.filesPath, this.state.files));
      this.report.sent++;
    }
    catch (e) {
      if (e instanceof ApiError && e.status === 409) {
        this.refused = true;
      }
      else if (e instanceof ApiError && e.status === 404) {
        // deleted on the site meanwhile: sent as a new note
        delete this.state.notes[id];
        await this.create(here);
      }
      else {
        throw e;
      }
    }
  }

  // Changed on both sides: merged, and the merge sent; else both kept
  private async merge(id: string, here: VaultNote, synced: SyncedNote, server: ServerNote): Promise<void> {
    const theirs = await this.vaultText(server);
    const mine   = here.parsed.text;
    const merged = mine === theirs ? theirs : mergeTexts(synced.base, mine, theirs);
    const tags   = [...new Set([...server.tags, ...here.parsed.tags])];

    if (merged === undefined) {
      await this.keepBoth(here, server);
    }
    else if (merged === theirs && sameTags(tags, server.tags)) {
      await this.write(server, here.file, theirs);
    }
    else {
      await this.send(id, here, { ...synced, version: server.version }, server.version, merged, tags);
      this.report.merged++;
    }
  }

  // Changed on both sides, not merged: the vault's kept as a copy in the
  // conflicts folder, and the site's written
  private async keepBoth(here: VaultNote, server: ServerNote): Promise<void> {
    const theirs = await this.vaultText(server);

    if (here.parsed.text !== theirs || !sameTags(here.parsed.tags, server.tags)) {
      const dir   = `${ this.root }/${ CONFLICTS_DIR }`;
      const stamp = new Date().toISOString().slice(0, 16).replace(/[:T]/g, '-');
      let path    = `${ dir }/${ here.file.basename } (${ stamp }).md`;

      await this.ensureFolder(dir);
      for (let i = 2; this.app.vault.getAbstractFileByPath(path) !== null; i++) {
        path = `${ dir }/${ here.file.basename } (${ stamp } ${ i }).md`;
      }
      await this.app.vault.create(path, here.content);
      this.report.conflicts++;
    }
    await this.write(server, here.file, theirs);
  }

  // A note written in the vault, made on the site
  private async create(here: VaultNote): Promise<void> {
    const place    = placeOf(here.file.path, this.root, FILES_DIR)!;
    const made     = await this.api.createNote({
      title:    place.baseName,
      markdown: toApiLinks(here.parsed.text, FILES_DIR),
      tags:     here.parsed.tags,
      folderId: await this.folderIdOf(place.folderPath),
    });
    const markdown = await this.siteText(made.id, here.parsed.text, here.file);
    const note     = markdown === toApiLinks(here.parsed.text, FILES_DIR)
      ? { ...made, markdown }
      : { ...await this.api.updateNote(made.id, { markdown, baseVersion: made.version }), markdown };

    await this.write(note, here.file, toVaultLinks(markdown, this.filesPath, this.state.files));
    this.report.created++;
  }

  // A folder renamed or moved on the site (its path under the root before and
  // now), moved here, its notes' paths with it
  private async moveFolder(before: string, after: string): Promise<void> {
    const from   = `${ this.root }/${ before }`;
    const to     = `${ this.root }/${ after }`;
    const folder = this.app.vault.getAbstractFileByPath(from);

    if (folder instanceof TFolder && this.app.vault.getAbstractFileByPath(to) === null) {
      await this.ensureFolder(dirOf(to));
      await this.app.fileManager.renameFile(folder, to);
      Object.values(this.state.notes).forEach((n) => {
        if (n.path.startsWith(`${ from }/`)) {
          n.path = to + n.path.slice(from.length);
        }
      });
    }
  }

  // Folders under the root left empty (their notes moved or deleted), the
  // deepest first
  private async removeEmptyFolders(): Promise<void> {
    const clear = async(folder: TFolder): Promise<void> => {
      for (const child of [...folder.children]) {
        if (child instanceof TFolder && ![FILES_DIR, CONFLICTS_DIR].includes(child.name)) {
          await clear(child);
          if (child.children.length === 0) {
            await this.app.vault.delete(child).catch(() => undefined);
          }
        }
      }
    };
    const root = this.app.vault.getAbstractFileByPath(this.root);

    if (root instanceof TFolder) {
      await clear(root);
    }
  }
}
