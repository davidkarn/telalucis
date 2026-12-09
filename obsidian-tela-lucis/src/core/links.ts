// Links to a note's files: as the API has them (/api/notes/assets/<id>) and
// as the vault does, once kept there (<root>/<files dir>/<id>.<ext>,
// embedded: ![[...]]); and files the reader embedded in a note themselves,
// to send.
export const ASSET_PATH = '/api/notes/assets/';

// The extensions of the files the API takes, by their type
export const EXTENSIONS: Record<string, string> = {
  'image/png':       'png',
  'image/jpeg':      'jpg',
  'image/gif':       'gif',
  'image/webp':      'webp',
  'application/pdf': 'pdf',
};

const FILE_EXTENSION = /\.(png|jpe?g|gif|webp|pdf)$/i;

const escaped = (text: string) => text.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');

// The ids of the files the API's Markdown links to
export const assetIdsIn = (markdown: string): string[] => (
  [...new Set([...markdown.matchAll(/\]\(\/api\/notes\/assets\/(\d+)\)/g)].map((m) => m[1]!))]
);

// The API's Markdown as the vault has it: links to files kept there (their
// extensions known) to the files; others left as they are
export const toVaultLinks = (markdown: string, filesPath: string, files: Record<string, string>): string => (
  markdown
    .replace(/!\[[^\]]*\]\(\/api\/notes\/assets\/(\d+)\)/g, (link, id: string) => (
      files[id] === undefined ? link : `![[${ filesPath }/${ id }.${ files[id] }]]`
    ))
    .replace(/(?<!!)\[([^\]]*)\]\(\/api\/notes\/assets\/(\d+)\)/g, (link, text: string, id: string) => (
      files[id] === undefined ? link : `[[${ filesPath }/${ id }.${ files[id] }|${ text }]]`
    ))
);

// The vault's Markdown as the API has it: links to files kept (by any path
// ending in the files' folder) back to the API's
export const toApiLinks = (markdown: string, filesDir: string): string => {
  const kept = `(?:[^\\]|]*/)?${ escaped(filesDir) }/(\\d+)\\.(?:png|jpe?g|gif|webp|pdf)`;

  return markdown
    .replace(new RegExp(`!\\[\\[${ kept }(?:\\|[^\\]]*)?\\]\\]`, 'g'), (_, id: string) => `![](${ ASSET_PATH }${ id })`)
    .replace(new RegExp(`(?<!!)\\[\\[${ kept }(?:\\|([^\\]]*))?\\]\\]`, 'g'), (_, id: string, text?: string) => (
      `[${ text ?? 'file' }](${ ASSET_PATH }${ id })`
    ));
};

// A file the reader embedded (an image or PDF of the vault's, not kept by a
// sync): the embed as written, and the path it links to
export type Embed = { text: string, link: string };

export const embedsIn = (markdown: string): Embed[] => [
  ...[...markdown.matchAll(/!\[\[([^\]|]+)(?:\|[^\]]*)?\]\]/g)].map((m) => ({ text: m[0], link: m[1]!.trim() })),
  ...[...markdown.matchAll(/!\[[^\]]*\]\(<?([^)>]+?)>?\)/g)].map((m) => ({ text: m[0], link: decodeURI(m[1]!.trim()) })),
].filter((e) => FILE_EXTENSION.test(e.link) && !/^[a-z]+:/i.test(e.link) && !e.link.startsWith(ASSET_PATH));

// An embed made a link to the file the API now has
export const withEmbedSent = (markdown: string, embed: Embed, assetId: string): string => (
  markdown.split(embed.text).join(`![](${ ASSET_PATH }${ assetId })`)
);
