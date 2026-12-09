# Tela Lucis Sync (Obsidian plugin)

Keeps your Tela Lucis notes in your Obsidian vault and, if you turn it on, sends the notes you
write or change there back to the site.

## Install (until it's in Obsidian's community plugins)

1. `npm install && npm run build` here, which makes `main.js`.
2. In your vault, make `.obsidian/plugins/tela-lucis-sync/` and copy `main.js` and `manifest.json`
   into it.
3. In Obsidian: Settings → Community plugins → turn on "Tela Lucis Sync".
4. On the site, open your account page and make a personal token ("Obsidian on my laptop").
5. In the plugin's settings, enter the site's address and the token.

For development, `npm run dev` rebuilds `main.js` on every change. A symlink from the vault's
plugin folder to this one saves copying it each time.

## What it does

- Your notes are files under one folder of the vault ("Tela Lucis" unless you change it). Each of
  your folders on the site is a folder there, and notes in no folder sit at its top.
- A file's frontmatter keeps the note's id and version (`tl_id`, `tl_version`: leave these alone),
  its tags (edit them), and where it's from (its book, author and a link to the page).
- The quoted text is a `> [!quote]` callout at the top. It belongs to the page it quotes, so
  changes to it aren't sent.
- Images and PDFs are kept in `_files` and embedded with `![[...]]`.
- It syncs when Obsidian opens, every 10 minutes (you can change this), 30 seconds after you
  change a note, and when you click the ribbon icon or run "Sync now".

At first it only receives your notes. Turn on "Send changes made here" once they look right.
After that:

- **New notes:** a file you create under the folder becomes a note on the site.
- **Titles and folders:** renaming a file changes the note's title. Moving it into another folder
  moves the note too, and a folder that's new to the site is created there.
- **Images:** an image or PDF you embed (pasted, or `![[file.png]]`) is uploaded with the note.
- **Changed on both sides:** if a note changed in Obsidian and on the site since the last sync,
  the two are merged line by line. If both changed the same or neighbouring lines, the site's
  version is kept and yours is saved as a copy in `_conflicts`.
- **Deleted in Obsidian:** the note is deleted on the site. You can turn this off. More than 10 in
  one sync are held back until you run "Sync, deleting on the site".
- **Deleted on the site:** the note's file goes to Obsidian's trash. If you'd changed it since the
  last sync, it's kept instead and becomes a new note.

Obsidian-only syntax (`[[links]]`, `==highlights==`, callouts, `%%comments%%`) is kept exactly as
written, though the site shows it as plain text.

The token is stored in the plugin's `data.json` inside your vault. If you sync your vault
somewhere, the token goes with it. You can delete it from your account page at any time.

## Tests

`npm test` runs the pure functions' tests (`src/core`).
