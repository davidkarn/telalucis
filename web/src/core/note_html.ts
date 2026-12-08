// Notes' formatted text (Note.bodyHtml) made safe to put in the page. The API
// keeps only the tags and attributes allowed (its core/rich_text.ts); this
// cleans it again, to the same, before it's shown, whatever reached the page:
// no scripts, event handlers, styles, forms, frames or SVG; links only to web
// pages (http, https) and email, opened apart and without the page that sent
// them; images only of the reader's notes' own (/api/notes/assets/<id>). A
// DOMPurify of its own, so its hooks touch nothing else (core/safe_html.ts).
import DOMPurify from 'dompurify'

export const ASSET_PATH = /^\/api\/notes\/assets\/\d{1,18}$/;

const LINK = /^(?:https?:\/\/|mailto:|\/api\/notes\/assets\/\d{1,18}$)/i;

const ALLOWED_TAGS = [
  'p', 'br', 'strong', 'em', 'u', 's', 'sub', 'sup', 'code', 'pre', 'blockquote', 'h1', 'h2', 'h3',
  'h4', 'h5', 'h6', 'ul', 'ol', 'li', 'a', 'img', 'hr', 'table', 'thead', 'tbody', 'tr', 'th', 'td',
];

const ALLOWED_ATTR = [
  'href', 'target', 'rel', 'src', 'alt', 'start', 'colspan', 'rowspan', 'data-type', 'data-checked',
];

const purifier = DOMPurify();

// the data attributes kept: those of task lists, as the editor makes them
const DATA_ATTR = new Set(['data-type', 'data-checked']);

purifier.addHook('uponSanitizeAttribute', (node, data) => {
  if (data.attrName.startsWith('data-') && !DATA_ATTR.has(data.attrName)) {
    data.keepAttr = false;
  }
  else if (data.attrName === 'src' && (node.nodeName !== 'IMG' || !ASSET_PATH.test(data.attrValue))) {
    data.keepAttr = false;
  }
  else if (data.attrName === 'href' && (node.nodeName !== 'A' || !LINK.test(data.attrValue))) {
    data.keepAttr = false;
  }
});

purifier.addHook('afterSanitizeAttributes', (node) => {
  if (node.nodeName === 'A') {
    node.setAttribute('target', '_blank');
    node.setAttribute('rel', 'noopener noreferrer nofollow');
  }
  else if (node.nodeName === 'IMG' && !node.hasAttribute('src')) {
    node.remove();
  }
});

export const safeNoteHtml = (html: string): string => (
  purifier.sanitize(html, {
    ALLOWED_TAGS,
    ALLOWED_ATTR,
    // (only DATA_ATTR, by the hook above)
    ALLOW_DATA_ATTR:     true,
    ALLOWED_URI_REGEXP:  LINK,
    KEEP_CONTENT:        true,
    FORBID_TAGS:         ['style', 'script', 'svg', 'math', 'iframe', 'form'],
  })
);

// A link's address as typed, if it may be one: a web page (http, https; one
// with no scheme taken for https) or an email address (mailto); null for any
// other (javascript:, data:...)
export const linkTarget = (typed: string): string | null => {
  // eslint-disable-next-line no-control-regex
  const url = typed.replace(/[\u0000- \u007F-\u009F]/g, '');

  if (url.length === 0) {
    return null;
  }
  else if (/^(?:https?:\/\/|mailto:)/i.test(url)) {
    return url;
  }
  else if (/^[^\s@/:]+@[^\s@/:]+\.[^\s@/:]+$/.test(url)) {
    return `mailto:${url}`;
  }
  else if (!/^[a-z][a-z0-9+.-]*:/i.test(url) && /^[^/]+\.[a-z]{2,}(?:[/?#].*)?$/i.test(url)) {
    return `https://${url}`;
  }
  else {
    return null;
  }
};
