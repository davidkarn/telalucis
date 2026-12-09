// The plugin's settings, and their tab in Obsidian's settings.
import { App, PluginSettingTab, Setting } from 'obsidian';
import type TelaLucisSync from './main.ts';

export type Settings = {
  // the site's address, e.g. https://example.org
  site: string,
  // a personal token, made on the site's account page
  token: string,
  // the vault's folder the notes are kept in
  root: string,
  // whether changes made in the vault are sent to the site (else the vault
  // only receives the site's)
  sending: boolean,
  // whether a note's file deleted in the vault deletes the note on the site
  deleting: boolean,
  // how often to sync, in minutes (0: only when asked)
  everyMinutes: number,
};

export const DEFAULT_SETTINGS: Settings = {
  site: '', token: '', root: 'Tela Lucis', sending: false, deleting: true, everyMinutes: 10,
};

// The folder, under the root, the notes' images and PDFs are kept in; and
// the one copies of notes changed on both sides are kept in. Neither is
// synced as notes.
export const FILES_DIR = '_files';
export const CONFLICTS_DIR = '_conflicts';

export class SettingsTab extends PluginSettingTab {
  constructor(app: App, private readonly plugin: TelaLucisSync) {
    super(app, plugin);
  }

  display(): void {
    const { containerEl } = this;
    const settings        = this.plugin.settings;
    containerEl.empty();

    new Setting(containerEl)
      .setName('Site address')
      .setDesc('The Tela Lucis site your notes are on, e.g. https://example.org')
      .addText((t) => t.setPlaceholder('https://').setValue(settings.site).onChange(async(v) => {
        settings.site = v.trim();
        await this.plugin.saveSettings();
      }));

    new Setting(containerEl)
      .setName('Personal token')
      .setDesc('Make one on your account page on the site. It can reach your notes, nothing else.')
      .addText((t) => {
        t.inputEl.type = 'password';
        t.setPlaceholder('tl_…').setValue(settings.token).onChange(async(v) => {
          settings.token = v.trim();
          await this.plugin.saveSettings();
        });
      });

    new Setting(containerEl)
      .setName('Folder')
      .setDesc('The vault\'s folder your notes are kept in, each of your folders on the site a folder in it. '
        + 'Changing it syncs your notes into the new folder from the start.')
      .addText((t) => t.setValue(settings.root).onChange(async(v) => {
        settings.root = v.trim().replace(/^\/+|\/+$/g, '') || DEFAULT_SETTINGS.root;
        await this.plugin.saveSettings();
      }));

    new Setting(containerEl)
      .setName('Send changes made here')
      .setDesc('Off: the vault only receives your notes from the site. On: notes you write or change here '
        + 'are sent to the site too (both changed: merged, or the vault\'s kept as a copy in '
        + `${ CONFLICTS_DIR }).`)
      .addToggle((t) => t.setValue(settings.sending).onChange(async(v) => {
        settings.sending = v;
        await this.plugin.saveSettings();
      }));

    new Setting(containerEl)
      .setName('Delete on the site notes deleted here')
      .setDesc('When sending changes: a note\'s file deleted in the vault deletes the note on the site. '
        + 'More than 10 at once are only deleted when you run "Sync, deleting on the site".')
      .addToggle((t) => t.setValue(settings.deleting).onChange(async(v) => {
        settings.deleting = v;
        await this.plugin.saveSettings();
      }));

    new Setting(containerEl)
      .setName('Sync every (minutes)')
      .setDesc('0: only when you ask (the ribbon\'s icon, or the command "Sync now").')
      .addText((t) => t.setValue(String(settings.everyMinutes)).onChange(async(v) => {
        const n               = Number(v);
        settings.everyMinutes = Number.isFinite(n) && n >= 0 ? Math.floor(n) : DEFAULT_SETTINGS.everyMinutes;
        await this.plugin.saveSettings();
      }));
  }
}
