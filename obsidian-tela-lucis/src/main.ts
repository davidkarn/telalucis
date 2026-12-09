// Tela Lucis Sync: the reader's notes on Tela Lucis kept in their vault, and
// (when they turn it on) what they write there sent back (see sync.ts).
// Syncs when Obsidian opens, every few minutes, shortly after a note there
// changes, and when asked (the ribbon's icon, or "Sync now").
import { debounce, Notice, Plugin, TFile } from 'obsidian';
import { ApiError, TelaLucisApi } from './api.ts';
import { emptyState, type SyncState } from './core/types.ts';
import { DEFAULT_SETTINGS, SettingsTab, type Settings } from './settings.ts';
import { MAX_DELETES, Syncer, type SyncReport } from './sync.ts';

type Data = { settings: Settings, state: SyncState };

// How long after a note changes here it's synced (when sending changes)
const AFTER_CHANGE_MS = 30_000;

// What a sync did, in a few words
const summaryOf = (r: SyncReport): string => [
  r.received > 0 ? `${ r.received } received` : '',
  r.created + r.sent > 0 ? `${ r.created + r.sent } sent` : '',
  r.merged > 0 ? `${ r.merged } merged` : '',
  r.deletedHere + r.deletedThere > 0 ? `${ r.deletedHere + r.deletedThere } deleted` : '',
  r.conflicts > 0 ? `${ r.conflicts } kept as copies (changed on both sides)` : '',
  r.deletesHeldBack > 0 ? `${ r.deletesHeldBack } deletions held back` : '',
].filter((s) => s.length > 0).join(', ') || 'nothing changed';

export default class TelaLucisSync extends Plugin {
  settings: Settings = { ...DEFAULT_SETTINGS };
  private state: SyncState = emptyState(DEFAULT_SETTINGS.root);
  private syncing = false;
  private timer: number | null = null;
  private statusEl: HTMLElement | null = null;

  async onload(): Promise<void> {
    const data    = (await this.loadData() ?? {}) as Partial<Data>;
    this.settings = { ...DEFAULT_SETTINGS, ...data.settings };
    this.state    = data.state ?? emptyState(this.settings.root);
    // (folders kept by name alone, before folders could be in folders: asked
    // for again, with the folders they're in)
    if (Object.values(this.state.folders).some((f) => typeof f === 'string')) {
      this.state = { ...this.state, cursor: '', folders: {} };
    }

    this.addSettingTab(new SettingsTab(this.app, this));
    this.statusEl = this.addStatusBarItem();
    this.addRibbonIcon('refresh-cw', 'Sync Tela Lucis notes', () => this.sync(true));
    this.addCommand({ id: 'sync-now', name: 'Sync now', callback: () => this.sync(true) });
    this.addCommand({
      id:       'sync-deleting',
      name:     `Sync, deleting on the site (even more than ${ MAX_DELETES }) notes deleted here`,
      callback: () => this.sync(true, true),
    });
    this.addCommand({
      id:       'start-over',
      name:     'Sync from the start (rewrite every note\'s file)',
      callback: async() => {
        this.state = emptyState(this.settings.root);
        await this.save();
        await this.sync(true);
      },
    });

    const soon = debounce(() => this.sync(false), AFTER_CHANGE_MS, true);
    this.registerEvent(this.app.vault.on('modify', (file) => {
      if (this.settings.sending && file instanceof TFile && file.path.startsWith(`${ this.settings.root }/`)) {
        soon();
      }
    }));

    this.app.workspace.onLayoutReady(() => {
      this.schedule();
      void this.sync(false);
    });
  }

  onunload(): void {
    this.unschedule();
  }

  private unschedule(): void {
    if (this.timer !== null) {
      window.clearInterval(this.timer);
      this.timer = null;
    }
  }

  private schedule(): void {
    this.unschedule();
    if (this.settings.everyMinutes > 0) {
      this.timer = window.setInterval(() => void this.sync(false), this.settings.everyMinutes * 60_000);
    }
  }

  private async save(): Promise<void> {
    await this.saveData({ settings: this.settings, state: this.state } satisfies Data);
  }

  async saveSettings(): Promise<void> {
    await this.save();
    this.schedule();
  }

  private status(text: string): void {
    this.statusEl?.setText(`Tela Lucis: ${ text }`);
  }

  // asked: by the reader (who's told what it did); manyDeletes: delete on the
  // site however many notes were deleted here
  async sync(asked: boolean, manyDeletes = false): Promise<void> {
    if (this.syncing) {
      return;
    }
    else if (this.settings.site.length === 0 || this.settings.token.length === 0) {
      if (asked) {
        new Notice('Tela Lucis: set the site\'s address and your token in the plugin\'s settings first.');
      }
      return;
    }

    this.syncing = true;
    this.status('syncing…');
    try {
      // (another folder: synced into from the start)
      if (this.state.root !== this.settings.root) {
        this.state = emptyState(this.settings.root);
      }
      const api    = new TelaLucisApi(this.settings.site, this.settings.token);
      const report = await new Syncer(this.app, api, this.settings, this.state, manyDeletes).run();
      await this.save();

      const time = new Date().toLocaleTimeString([], { hour: '2-digit', minute: '2-digit' });
      this.status(report.errors.length > 0 ? `synced ${ time }, with errors` : `synced ${ time }`);
      report.errors.forEach((e) => console.warn('Tela Lucis sync:', e));
      if (asked || report.conflicts > 0 || report.errors.length > 0 || report.deletesHeldBack > 0) {
        new Notice(`Tela Lucis: ${ summaryOf(report) }${ report.errors.length > 0
          ? `. ${ report.errors.length } couldn't be synced (see the console): ${ report.errors[0] }`
          : '' }${ report.deletesHeldBack > 0
          ? `. To delete them on the site too, run "Sync, deleting on the site".`
          : '' }`, 10_000);
      }
    }
    catch (e) {
      await this.save();
      const message = e instanceof ApiError && e.status === 401
        ? 'the token was refused (deleted, or mistyped?)'
        : e instanceof Error ? e.message : String(e);
      this.status('not synced');
      new Notice(`Tela Lucis: couldn't sync: ${ message }`, 10_000);
      console.error('Tela Lucis sync', e);
    }
    finally {
      this.syncing = false;
    }
  }
}
