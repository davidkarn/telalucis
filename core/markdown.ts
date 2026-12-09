// Notes' text as Markdown, for syncing them with a Markdown app (an Obsidian
// vault; see core/note_sync.ts): a note's HTML (as core/rich_text.ts cleans
// it) written as Markdown, and Markdown read as HTML. What's read is cleaned
// as any note's HTML before it's kept (raw HTML in Markdown is let through
// here, as Markdown allows, for <u>, <sub> and <sup>: cleanHtml keeps only
// what it allows). Pure functions.
//
// Lists of checkboxes ("- [ ] ", "- [x] ") are the editor's task lists
// (<ul data-type="taskList"> of <li data-type="taskItem" data-checked>); a
// line break is a line break, as Obsidian has it.
import { gfm } from '@joplin/turndown-plugin-gfm';
import MarkdownIt from 'markdown-it';
import { parse, type HTMLElement } from 'node-html-parser';
import TurndownService from 'turndown';

const markdownIt = new MarkdownIt({ html: true, linkify: true, breaks: true });

// A list item's checkbox, as Markdown writes it at its start
const CHECKBOX = /^\[([ xX])\]\s+/;

// The first text a list item holds, where its checkbox would be
const firstTextOf = (li: HTMLElement): { text: string, el: HTMLElement } | undefined => {
  const first = li.childNodes.find((n) => n.nodeType !== 3 || n.rawText.trim().length > 0);
  if (first === undefined) {
    return undefined;
  }
  else if (first.nodeType === 3) {
    return { text: first.rawText, el: li };
  }
  else {
    const el = first as HTMLElement;
    return el.rawTagName?.toLowerCase() === 'p' ? firstTextOf(el) : undefined;
  }
};

// A list of checkboxes made a task list: each of its items with one
const withTaskLists = (html: string): string => {
  const root = parse(html);

  root.querySelectorAll('ul').forEach((ul) => {
    const items  = ul.childNodes.filter((n): n is HTMLElement => (
      n.nodeType === 1 && (n as HTMLElement).rawTagName.toLowerCase() === 'li'
    ));
    const firsts = items.map(firstTextOf);

    if (items.length > 0 && firsts.every((f) => f !== undefined && CHECKBOX.test(f.text.trimStart()))) {
      ul.setAttribute('data-type', 'taskList');
      items.forEach((li, i) => {
        const first   = firsts[i]!;
        const checked = CHECKBOX.exec(first.text.trimStart())![1] !== ' ';
        const text    = first.el.childNodes.find((n) => n.nodeType === 3 && n.rawText.trim().length > 0)!;

        text.textContent = text.textContent.trimStart().replace(CHECKBOX, '');
        li.setAttribute('data-type', 'taskItem');
        li.setAttribute('data-checked', checked ? 'true' : 'false');
      });
    }
  });
  return root.toString();
};

// Markdown as HTML, to clean (cleanHtml) before keeping
export const markdownHtml = (markdown: string): string => withTaskLists(markdownIt.render(markdown)).trim();

const turndown = new TurndownService({
  headingStyle:     'atx',
  codeBlockStyle:   'fenced',
  bulletListMarker: '-',
  emDelimiter:      '*',
  hr:               '---',
});
turndown.use(gfm);
turndown.keep(['u', 'sub', 'sup']);

// The text a list item holds, its lines after the first indented under its
// marker
const listItemText = (content: string, marker: string): string => (
  marker + content
    .replace(/^\n+/, '')
    .replace(/\n+$/, '')
    .replace(/\n{3,}/g, '\n\n')
    .replace(/\n(?=.)/g, `\n${ ' '.repeat(marker.length) }`)
    + '\n'
);

turndown.addRule('listItem', {
  filter:      'li',
  replacement: (content, node) => {
    const li     = node as unknown as globalThis.HTMLElement;
    const parent = li.parentNode as globalThis.HTMLElement | null;
    const isTask = li.getAttribute('data-type') === 'taskItem';
    const start  = Number(parent?.getAttribute('start') ?? 1);
    const index  = parent === null ? 0 : Array.prototype.indexOf.call(parent.children, li);
    const marker = parent?.nodeName === 'OL'
      ? `${ (Number.isFinite(start) ? start : 1) + index }. `
      : isTask
        ? `- [${ li.getAttribute('data-checked') === 'true' ? 'x' : ' ' }] `
        : '- ';
    return listItemText(content, marker);
  },
});

// A list item's one paragraph is its text alone (so the list is tight)
turndown.addRule('listItemParagraph', {
  filter: (node) => (
    node.nodeName === 'P' && node.parentNode?.nodeName === 'LI'
      && Array.prototype.filter.call(node.parentNode.childNodes, (n: Node) => n.nodeName === 'P').length === 1
  ),
  replacement: (content) => `${ content }\n`,
});

// A note's HTML (cleaned) as Markdown
export const htmlMarkdown = (html: string): string => turndown.turndown(html).trim();
