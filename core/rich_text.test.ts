import { describe, expect, it } from '@jest/globals';
import { assetIdOf, cleanHtml, escapeHtml, htmlText, safeHref, textHtml } from './rich_text.ts';

describe('cleanHtml', () => {
  it('keeps the formatting allowed', () => {
    const html = '<h2>Title</h2><p><strong>bold</strong> <em>it</em> <u>u</u> <s>s</s> <code>c</code></p>'
      + '<ul><li>one</li></ul><ol start="3"><li>two</li></ol><blockquote><p>q</p></blockquote><hr>'
      + '<pre><code>x &lt; y</code></pre>';
    expect(cleanHtml(html)).toBe(html);
  });

  it('keeps task lists and tables as the editor makes them', () => {
    const html = '<ul data-type="taskList"><li data-type="taskItem" data-checked="true"><p>done</p></li></ul>'
      + '<table><tbody><tr><th colspan="2">h</th></tr><tr><td>a</td><td rowspan="1">b</td></tr></tbody></table>';
    expect(cleanHtml(html)).toBe(html);
  });

  it('renames b, i and strike, and makes divs paragraphs', () => {
    expect(cleanHtml('<div><b>a</b><i>b</i><strike>c</strike></div><div><div>d</div></div>'))
      .toBe('<p><strong>a</strong><em>b</em><s>c</s></p><p>d</p>');
  });

  it('leaves out scripts, styles, handlers and other tags, keeping text', () => {
    expect(cleanHtml('<p onclick="alert(1)" style="color:red" class="x">a<script>alert(1)</script></p>'))
      .toBe('<p>a</p>');
    expect(cleanHtml('<style>p{}</style><svg onload="alert(1)"><text>t</text></svg><span>kept</span>'))
      .toBe('kept');
    expect(cleanHtml('<iframe src="https://evil.example"></iframe><p>x</p>')).toBe('<p>x</p>');
    expect(cleanHtml('<math><mi xlink:href="javascript:alert(1)">m</mi></math><p>y</p>')).toBe('<p>y</p>');
  });

  it('escapes text, and markup written as text stays text', () => {
    expect(cleanHtml('<p>&lt;script&gt;alert(1)&lt;/script&gt; &amp; "q" \'s</p>'))
      .toBe('<p>&lt;script&gt;alert(1)&lt;/script&gt; &amp; &quot;q&quot; &#39;s</p>');
  });

  it('keeps links to web pages and email only, opened apart', () => {
    expect(cleanHtml('<a href="https://example.com/?a=1&amp;b=&quot;2&quot;">x</a>'))
      .toBe('<a href="https://example.com/?a=1&amp;b=&quot;2&quot;" target="_blank" rel="noopener noreferrer nofollow">x</a>');
    for (const href of [
      'javascript:alert(1)', 'JaVaScRiPt:alert(1)', ' javascript:alert(1)', 'jav&#x09;ascript:alert(1)',
      'java\u0000script:alert(1)', 'data:text/html;base64,PHNjcmlwdD4=', 'vbscript:x', '//evil.example', '/other',
    ]) {
      expect(cleanHtml(`<a href="${ href }">x</a>`)).toBe('x');
    }
  });

  it('keeps images of notes\' own files only', () => {
    expect(cleanHtml('<img src="/api/notes/assets/12" alt="a&quot;b" onerror="alert(1)">'))
      .toBe('<img src="/api/notes/assets/12" alt="a&quot;b">');
    expect(cleanHtml('<p>x<img src="https://tracker.example/p.gif"><img src="x" onerror="alert(1)"></p>')).toBe('<p>x</p>');
    expect(cleanHtml('<img src="javascript:alert(1)">')).toBe('');
  });

  it('can\'t be broken out of by attribute quoting', () => {
    expect(cleanHtml('<img src="/api/notes/assets/1" alt=\'"><script>alert(1)</script>\'>'))
      .toBe('<img src="/api/notes/assets/1" alt="&quot;&gt;&lt;script&gt;alert(1)&lt;/script&gt;">');
  });

  it('is empty for HTML with nothing in it', () => {
    expect(cleanHtml('<p> </p><div><br></div>')).toBe('');
    expect(cleanHtml('<script>x</script>')).toBe('');
  });

  it('cleans what it made to the same', () => {
    const once = cleanHtml('<div>a<br>b</div><a href="mailto:x@y.z">m</a><p>c &amp; d</p>');
    expect(cleanHtml(once)).toBe(once);
  });
});

describe('htmlText and textHtml', () => {
  it('reads HTML\'s text, its blocks as paragraphs', () => {
    expect(htmlText('<h2>T</h2><p>a <strong>b</strong><br>c</p><ul><li>x</li><li>y &amp; z</li></ul>'))
      .toBe('T\n\na b\nc\n\nx\n\ny & z');
  });

  it('makes text HTML, escaped', () => {
    expect(textHtml('a <b>\nc\n\n d & e ')).toBe('<p>a &lt;b&gt;<br>c</p><p>d &amp; e</p>');
  });
});

describe('safeHref, assetIdOf and escapeHtml', () => {
  it('checks addresses and asset paths', () => {
    expect(safeHref('http://a.b')).toBe('http://a.b');
    expect(safeHref('\tjavascript:x')).toBeUndefined();
    expect(assetIdOf('/api/notes/assets/42')).toBe('42');
    expect(assetIdOf('/api/notes/assets/42/../x')).toBeUndefined();
    expect(escapeHtml('<a href="x">\'&')).toBe('&lt;a href=&quot;x&quot;&gt;&#39;&amp;');
  });
});
