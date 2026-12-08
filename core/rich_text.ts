// The formatted text of notes (notes.body_html; see
// migrations/0053_rich_notes.ts): HTML cleaned to a few tags and attributes,
// whatever it came from (the editor, an Evernote note), before it's kept. The
// HTML is parsed and written out again from scratch: each text escaped, each
// attribute's value checked and escaped, any tag not allowed left out (its
// text kept, but for those whose content is never text: scripts, styles,
// SVG...), so what's kept is only ever what's allowed here, well formed. The
// web app cleans it again before showing it (web/src/core/rich_text.ts).
// Links go only to web pages (http, https) and email; images only to a note's
// own (ASSET_PATH). Pure functions.
import { parse, type HTMLElement, type Node } from 'node-html-parser';

// Where a note's images and files are (see api/notes.controller.ts): the web
// app's path, the API's /notes/assets/<id>
export const ASSET_PATH = '/api/notes/assets/';

export const assetUrl = (id: string): string => `${ ASSET_PATH }${ id }`;

// The id of the asset a URL is of; undefined for one that isn't an asset's
export const assetIdOf = (url: string): string | undefined => (
  new RegExp(`^${ ASSET_PATH.replace(/\//g, '\\/') }(\\d{1,18})$`).exec(url)?.[1]
);

// The most HTML a note keeps
export const MAX_HTML_LENGTH = 500_000;

const ELEMENT = 1;
const TEXT    = 3;

// The tags kept, and those kept as another (as the editor has them)
const KEPT                            = new Set([
  'p', 'br', 'strong', 'em', 'u', 's', 'sub', 'sup', 'code', 'pre', 'blockquote', 'h1', 'h2', 'h3',
  'h4', 'h5', 'h6', 'ul', 'ol', 'li', 'a', 'img', 'hr', 'table', 'thead', 'tbody', 'tr', 'th', 'td',
]);
const RENAMED: Record<string, string> = { b: 'strong', i: 'em', strike: 's', del: 's', ins: 'u' };

// Tags left out with all they hold
const DROPPED = new Set([
  'script', 'style', 'iframe', 'object', 'embed', 'head', 'title', 'meta', 'link', 'base', 'form',
  'input', 'button', 'select', 'option', 'textarea', 'svg', 'math', 'template', 'noscript', 'canvas',
  'audio', 'video', 'source', 'frame', 'frameset', 'applet', 'en-crypt',
]);

// Blocks: a div holding none of them is a paragraph, one holding some is
// left out (what it holds kept)
const BLOCKS = new Set([
  'p', 'div', 'pre', 'blockquote', 'h1', 'h2', 'h3', 'h4', 'h5', 'h6', 'ul', 'ol', 'li', 'hr',
  'table', 'tr', 'td', 'th', 'thead', 'tbody',
]);

const VOID = new Set(['br', 'img', 'hr']);

export const escapeHtml = (text: string): string => text
  .replace(/&/g, '&amp;')
  .replace(/</g, '&lt;')
  .replace(/>/g, '&gt;')
  .replace(/"/g, '&quot;')
  .replace(/'/g, '&#39;');

// A link's address, if it may be kept: http(s) or mailto (whitespace and
// control characters, which browsers skip, aren't let hide another scheme),
// or a note's file
export const safeHref = (raw: string): string | undefined => {
  // eslint-disable-next-line no-control-regex
  const url = raw.replace(/[\u0000- \u007F-\u009F]/g, '');
  return /^(https?:\/\/|mailto:)/i.test(url) || assetIdOf(url) !== undefined ? url : undefined;
};

const digits = (raw: string | undefined, max: number): string | undefined => (
  raw !== undefined && /^\d{1,3}$/.test(raw) && Number(raw) >= 1 && Number(raw) <= max ? raw : undefined
);

// The attributes an element keeps, checked (undefined: left out)
const attributesOf = (tag: string, el: HTMLElement): [string, string | undefined][] => {
  const a = el.attributes;

  switch (tag) {
  case 'a': {
    const href = safeHref(a['href'] ?? '');
    return href === undefined
      ? []
      : [['href', href], ['target', '_blank'], ['rel', 'noopener noreferrer nofollow']];
  }
  case 'img': {
    const src = assetIdOf(a['src'] ?? '') === undefined ? undefined : a['src'];
    return [['src', src], ['alt', a['alt']?.slice(0, 300)]];
  }
  case 'ol':
    return [['start', digits(a['start'], 999)]];
  case 'ul':
    return [['data-type', a['data-type'] === 'taskList' ? 'taskList' : undefined]];
  case 'li':
    return a['data-type'] === 'taskItem'
      ? [['data-type', 'taskItem'], ['data-checked', a['data-checked'] === 'true' ? 'true' : 'false']]
      : [];
  case 'td':
  case 'th':
    return [['colspan', digits(a['colspan'], 50)], ['rowspan', digits(a['rowspan'], 50)]];
  default:
    return [];
  }
};

const hasBlock = (el: HTMLElement): boolean => (
  el.childNodes.some((c) => c.nodeType === ELEMENT
    && (BLOCKS.has((c as HTMLElement).rawTagName?.toLowerCase() ?? '') || hasBlock(c as HTMLElement)))
);

// A node written out, cleaned
const cleanNode = (node: Node): string => {
  if (node.nodeType === TEXT) {
    return escapeHtml(node.text);
  }
  else if (node.nodeType !== ELEMENT) {
    return '';
  }
  else {
    const el   = node as HTMLElement;
    const raw  = el.rawTagName?.toLowerCase() ?? '';
    const tag  = raw === 'div' ? (hasBlock(el) ? '' : 'p') : RENAMED[raw] ?? raw;
    const kids = () => el.childNodes.map(cleanNode).join('');

    if (DROPPED.has(raw)) {
      return '';
    }
    else if (!KEPT.has(tag)) {
      // unknown, or a div of blocks: what it holds, kept
      return kids();
    }
    else {
      const attributes = attributesOf(tag, el)
        .filter((kv): kv is [string, string] => kv[1] !== undefined)
        .map(([k, v]) => ` ${ k }="${ escapeHtml(v) }"`)
        .join('');

      if (tag === 'img' && !attributes.includes(' src=')) {
        return '';
      }
      else if (tag === 'a' && !attributes.includes(' href=')) {
        // a link to an address not allowed: its text
        return kids();
      }
      else if (VOID.has(tag)) {
        return `<${ tag }${ attributes }>`;
      }
      else {
        return `<${ tag }${ attributes }>${ kids() }</${ tag }>`;
      }
    }
  }
};

// HTML cleaned to what's allowed (see above); '' for HTML with no text, image
// or rule in it
export const cleanHtml = (html: string): string => {
  const root    = parse(html.slice(0, MAX_HTML_LENGTH), {
    comment:            false,
    lowerCaseTagName:   true,
    blockTextElements:  { script: true, style: true, noscript: true },
  });
  const cleaned = root.childNodes.map(cleanNode).join('');

  return /<(img|hr)\b/.test(cleaned) || htmlText(cleaned).length > 0 ? cleaned : '';
};

// HTML's plain text: its blocks apart by a blank line, its line breaks as
// lines (for searching, and for notes listed as text)
export const htmlText = (html: string): string => {
  const root            = parse(html, { comment: false, blockTextElements: { script: true, style: true } });
  const parts: string[] = [];

  const walk = (node: Node): void => {
    if (node.nodeType === TEXT) {
      parts.push(node.text);
    }
    else if (node.nodeType === ELEMENT) {
      const tag = (node as HTMLElement).rawTagName?.toLowerCase() ?? '';
      if (tag === 'br') {
        parts.push('\n');
      }
      else {
        node.childNodes.forEach(walk);
        parts.push(BLOCKS.has(tag) ? '\n\n' : '');
      }
    }
  };

  root.childNodes.forEach(walk);
  return parts.join('')
    .split(/\n\s*\n/)
    .map((para) => para.split('\n').map((line) => line.replace(/[^\S\n]+/g, ' ').trim()).join('\n').trim())
    .filter((para) => para.length > 0)
    .join('\n\n');
};

// Plain text as HTML: its paragraphs (apart by a blank line), its lines kept
export const textHtml = (text: string): string => (
  text
    .replace(/\r\n?/g, '\n')
    .split(/\n\s*\n/)
    .map((para) => para.trim())
    .filter((para) => para.length > 0)
    .map((para) => `<p>${ para.split('\n').map(escapeHtml).join('<br>') }</p>`)
    .join('')
);
