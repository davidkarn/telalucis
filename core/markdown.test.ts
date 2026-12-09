import { describe, expect, it } from '@jest/globals';
import { htmlMarkdown, markdownHtml } from './markdown.ts';
import { cleanHtml } from './rich_text.ts';

// Markdown as a note's HTML is kept: read, then cleaned
const kept = (markdown: string): string => cleanHtml(markdownHtml(markdown));

describe('htmlMarkdown', () => {
  it('writes the editor\'s formatting as Markdown', () => {
    expect(htmlMarkdown('<h2>Head</h2><p><strong>b</strong> <em>i</em> <s>s</s> <code>c</code> '
      + '<a href="https://example.org" target="_blank">l</a></p><blockquote><p>q</p></blockquote><hr>'))
      .toBe('## Head\n\n**b** *i* ~~s~~ `c` [l](https://example.org)\n\n> q\n\n---');
  });

  it('keeps underlining, subscripts and superscripts as HTML', () => {
    expect(htmlMarkdown('<p><u>u</u> H<sub>2</sub>O x<sup>2</sup></p>')).toBe('<u>u</u> H<sub>2</sub>O x<sup>2</sup>');
  });

  it('writes tight lists, numbered from their start, nested under their items', () => {
    expect(htmlMarkdown('<ol start="3"><li><p>three</p><ul><li><p>a</p></li><li><p>b</p></li></ul></li>'
      + '<li><p>four</p></li></ol>'))
      .toBe('3. three\n   - a\n   - b\n4. four');
  });

  it('writes task lists as checkboxes', () => {
    expect(htmlMarkdown('<ul data-type="taskList"><li data-type="taskItem" data-checked="true"><p>done</p></li>'
      + '<li data-type="taskItem" data-checked="false"><p>to do</p></li></ul>'))
      .toBe('- [x] done\n- [ ] to do');
  });

  it('writes tables and images', () => {
    expect(htmlMarkdown('<table><tbody><tr><th>a</th><th>b</th></tr><tr><td>1</td><td>2</td></tr></tbody></table>'
      + '<p><img src="/api/notes/assets/5" alt="pic"></p>'))
      .toBe('| a   | b   |\n| --- | --- |\n| 1   | 2   |\n\n![pic](/api/notes/assets/5)');
  });

  it('escapes what Markdown would read as formatting', () => {
    expect(htmlMarkdown('<p>*not bold* and 1. not a list</p>')).toBe('\\*not bold\\* and 1. not a list');
  });
});

describe('markdownHtml', () => {
  it('reads checkboxes as a task list, and a list with some only as a list', () => {
    expect(kept('- [ ] a\n- [x] **b**')).toBe(
      '<ul data-type="taskList">\n<li data-type="taskItem" data-checked="false">a</li>\n'
      + '<li data-type="taskItem" data-checked="true"><strong>b</strong></li>\n</ul>',
    );
    expect(kept('- [ ] a\n- b')).toBe('<ul>\n<li>[ ] a</li>\n<li>b</li>\n</ul>');
  });

  it('reads a line break as one', () => {
    expect(kept('one\ntwo')).toBe('<p>one<br>\ntwo</p>');
  });

  it('leaves Obsidian\'s own syntax as text', () => {
    expect(kept('==hi== [[Wiki link]] %%c%%')).toBe('<p>==hi== [[Wiki link]] %%c%%</p>');
  });

  it('keeps nothing unsafe, as HTML or as Markdown', () => {
    const html = kept('<script>alert(1)</script>\n\n<img src=x onerror=alert(1)><p onclick="x()">p</p>');
    expect(html).not.toMatch(/script|alert|onerror|onclick|<img/);
    expect(html).toContain('<p>p</p>');
    expect(kept('[x](javascript:alert(1)) ![i](https://tracker.example/i.png)'))
      .toBe('<p>[x](javascript:alert(1)) </p>');
    expect(kept('<a href="java\tscript:alert(1)">a</a>')).toBe('<p>a</p>');
  });

  it('reads what htmlMarkdown wrote as the same HTML', () => {
    const html = '<h2>Head</h2>\n<p>Some <strong>bold</strong> and <a href="https://x.org" target="_blank" '
      + 'rel="noopener noreferrer nofollow">link</a> <u>u</u></p>\n<ul data-type="taskList">\n'
      + '<li data-type="taskItem" data-checked="true">done</li>\n</ul>\n<blockquote>\n<p>q</p>\n</blockquote>';
    expect(kept(htmlMarkdown(html))).toBe(html);
  });
});
