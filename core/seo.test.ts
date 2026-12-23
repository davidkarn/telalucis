import { describe, expect, it } from '@jest/globals';
import {
  authorName, bookDocument, bookInitialData, categoriesDocument, categoryDocument, citedWorks, homeDocument, sectionsList, bookPreloads, contentsList, escapeHtml, issueTitle, openBooksDocument, pageLabel, pageTexts,
  renderDocument, robotsTxt, seoRouteOf, sitemapNames, sitemapOf, truncate, urlsetXml,
  SITEMAP_SIZE, type BookForSeo, type PageForSeo,
} from './seo.ts';

const ORIGIN = 'https://example.org';

const TEMPLATE = '<html><head><meta charset="UTF-8" />\n<title>Books</title></head>'
  + '<body><div id="root"></div></body></html>';

const book = (over: Partial<BookForSeo> = {}): BookForSeo => ({
  id:        'aristotle-politics',
  title:     'Politics',
  author:    'Aristotle',
  authors:   [{ id: '56', name: 'Aristotle' }],
  issue:     null,
  pageCount: 104,
  contents:  [{ pageId: 3, label: 'Book I' }],
  language:  'en',
  sections:  [],
  ...over,
});

const page = (over: Partial<PageForSeo> = {}): PageForSeo => ({
  pageNumber:        20,
  printedPageNumber: '12',
  blocks:            [
    { label: 'PageHeader', html: '<p>Politics</p>' },
    { label: 'SectionHeader', html: '<h2>CHAPTER VI</h2>' },
    { label: 'Text', html: '<p>It is also <i>nearly</i> the same<sup>1</sup> in the Laws.</p>' },
    { label: 'Footnote', html: '<p><sup>1</sup> Plato, Laws 739.</p>' },
    { label: 'PageFooter', html: '<p>12</p>' },
  ],
  previousPageId: 19,
  nextPageId:     21,
  ...over,
});

describe('seoRouteOf', () => {
  it('reads the app\'s public routes', () => {
    expect(seoRouteOf('/')).toEqual({ kind: 'home' });
    expect(seoRouteOf('/authors')).toEqual({ kind: 'authors' });
    expect(seoRouteOf('/authors/56')).toEqual({ kind: 'author', authorId: '56' });
    expect(seoRouteOf('/journals/2/issues/102')).toEqual({ kind: 'journalIssue', journalId: '2', issueId: '102' });
  });

  it('reads one book, with its volume and page, its id decoded', () => {
    expect(seoRouteOf('/books/A%2520Manual/volumes/2/pages/14')).toEqual({
      kind: 'book', bookId: 'A%20Manual', volume: 2, pageId: 14,
    });
    expect(seoRouteOf('/books/x')).toEqual({ kind: 'book', bookId: 'x' });
  });

  it('reads several books open side by side', () => {
    expect(seoRouteOf('/books/a/pages/3/books/b')).toEqual({ kind: 'books', bookIds: ['a', 'b'] });
  });

  it('leaves other paths, and malformed ones, to the app', () => {
    expect(seoRouteOf('/categories')).toEqual({ kind: 'categories' });
    expect(seoRouteOf('/categories/12')).toEqual({ kind: 'category', categoryId: '12' });
    expect(seoRouteOf('/tl-admin/books')).toEqual({ kind: 'other' });
    expect(seoRouteOf('/books/a/chapters/3')).toEqual({ kind: 'other' });
    expect(seoRouteOf('/books/%E0%A4%A')).toEqual({ kind: 'other' });
  });
});

describe('escapeHtml and truncate', () => {
  it('escapes markup and quotes', () => {
    expect(escapeHtml('<a href="x">O\'Neil & co</a>')).toBe('&lt;a href=&quot;x&quot;&gt;O&#39;Neil &amp; co&lt;/a&gt;');
  });

  it('cuts between words', () => {
    expect(truncate('one two three four', 12)).toBe('one two…');
    expect(truncate('short', 12)).toBe('short');
  });
});

describe('pageLabel', () => {
  it('numbers pages printed with a number, and names those printed with a part', () => {
    expect(pageLabel({ printedPageNumber: '12', pageNumber: 20 })).toBe('p. 12');
    expect(pageLabel({ printedPageNumber: 'xiv', pageNumber: 2 })).toBe('p. xiv');
    expect(pageLabel({ printedPageNumber: 'Book II, Chapter 6', pageNumber: 20 })).toBe('Book II, Chapter 6');
    expect(pageLabel({ printedPageNumber: '', pageNumber: 3 })).toBe('page 3');
  });
});

describe('pageTexts', () => {
  it('leaves out running headers and footers, and footnote markers', () => {
    expect(pageTexts(page())).toEqual([
      { label: 'SectionHeader', text: 'CHAPTER VI' },
      { label: 'Text', text: 'It is also nearly the same in the Laws.' },
      { label: 'Footnote', text: 'Plato, Laws 739.' },
    ]);
  });
});

describe('contentsList', () => {
  it('names each entry after those it is in', () => {
    expect(contentsList([{
      partType:     'book',
      partValue:    '1',
      pageId:       3,
      childEntries: [
        { partType: 'chapter', partValue: '2', pageId: 4, childEntries: [] },
        { partType: 'chapter', partValue: '3', pageId: 6, label: 'On Slavery', childEntries: [] },
      ],
    }])).toEqual([
      { pageId: 3, label: 'Book 1' },
      { pageId: 4, label: 'Book 1, Chapter 2' },
      { pageId: 6, label: 'Book 1, On Slavery' },
    ]);
  });
});

describe('issueTitle', () => {
  it('names an issue as the web app does', () => {
    expect(issueTitle({
      id:          '102',
      journalId:   '2',
      journalName: 'The Modern Schoolman',
      startDate:   '1927-11-01',
      endDate:     '1927-11-30',
      volume:      '4',
      number:      '2',
    })).toBe('Vol. 4, No. 2 · November 1927');
  });
});

describe('bookDocument', () => {
  it('gives a page its own title, description, canonical URL and text', () => {
    const doc = bookDocument(ORIGIN, book(), page());

    expect(doc.title).toBe('Politics - Aristotle, p. 12');
    expect(doc.description).toBe('CHAPTER VI It is also nearly the same in the Laws.');
    expect(doc.canonicalUrl).toBe(`${ ORIGIN }/books/aristotle-politics/pages/20`);
    expect(doc.index).toBe(true);
    expect(doc.body).toContain('<h2>CHAPTER VI</h2>');
    expect(doc.body).toContain('<a href="/books/aristotle-politics/pages/21">Next page</a>');
    expect(doc.body).toContain('<a href="/authors/56">Aristotle</a>');
    expect(doc.body).not.toContain('Politics</p><h2>');
    expect(doc.jsonLd).toMatchObject({ '@type': 'WebPage', isPartOf: { '@type': 'Book', numberOfPages: 104 } });
  });

  it('lists a book\'s contents, and describes it when it has no page open', () => {
    const doc = bookDocument(ORIGIN, book({ coverPhotoPath: 'covers/p.jpg' }));

    expect(doc.title).toBe('Politics - Aristotle');
    expect(doc.description).toBe('Politics, by Aristotle, 104 pages.');
    expect(doc.canonicalUrl).toBe(`${ ORIGIN }/books/aristotle-politics`);
    expect(doc.imageUrl).toBe(`${ ORIGIN }/covers/p.jpg`);
    expect(doc.body).toContain('<a href="/books/aristotle-politics/pages/3">Book I</a>');
  });

  it('makes a journal article a ScholarlyArticle in its issue', () => {
    const doc = bookDocument(ORIGIN, book({
      id:    'res-philosophica_1927-11_4_2_p24',
      issue: {
        id:          '102',
        journalId:   '2',
        journalName: 'The Modern Schoolman',
        startDate:   '1927-11-01',
        endDate:     '1927-11-30',
        volume:      '4',
        number:      '2',
      },
    }));

    expect(doc.jsonLd).toMatchObject({
      '@type':  'ScholarlyArticle',
      isPartOf: { '@type': 'PublicationIssue', url: `${ ORIGIN }/journals/2/issues/102` },
    });
    expect(doc.description).toBe('Politics, by Aristotle, in The Modern Schoolman, Vol. 4, No. 2 · November 1927.');
  });

  it('lists its reading sections when it has no table of contents', () => {
    const doc = bookDocument(ORIGIN, book({
      contents: [],
      sections: sectionsList([
        { title: 'Chapter 1', firstPageId: 5, lastPageId: 9 },
        { title: 'Chapter 2', part: { number: 2, of: 3 }, firstPageId: 10, lastPageId: 12 },
        { title: ' ', firstPageId: 13, lastPageId: 14 },
      ]),
    }));

    expect(doc.body).toContain('<a href="/books/aristotle-politics/pages/5">Chapter 1</a>');
    expect(doc.body).toContain('<a href="/books/aristotle-politics/pages/10">Chapter 2 (part 2 of 3)</a>');
    expect(doc.body).not.toContain('/pages/13');
  });

  it('lists its categories and the books citing it, cited by it and related to it', () => {
    const doc = bookDocument(ORIGIN, book({
      overview: {
        categories: [{ id: '7', group: 'Subject', name: 'Ethics' }, { id: '9', group: 'Era', name: 'Ancient' }],
        citedBy:    [{ id: 'aquinas-politics', title: 'In Politicorum', author: 'Aquinas' }],
        cites:      [{ id: 'plato-laws', title: 'Laws', author: 'Plato' }],
        related:    [],
      },
    }));

    expect(doc.body).toContain('<h2>Categories</h2><ul><li><a href="/categories/7">Ethics</a>');
    expect(doc.body).toContain('<h2>Cited by</h2><ul><li><a href="/books/aquinas-politics">In Politicorum</a>');
    expect(doc.body).toContain('<a href="/books/plato-laws">Laws</a>');
    expect(doc.body).not.toContain('Related books');
    expect(doc.description).toBe('Politics, by Aristotle, 104 pages. On Ethics.');
    expect(doc.jsonLd).toMatchObject({
      inLanguage: 'en', keywords: 'Ethics, Ancient', citation: [{ name: 'Laws', url: `${ ORIGIN }/books/plato-laws` }],
    });
  });

  it('links the works a page cites that are in the library, once each', () => {
    const laws  = { title: 'Laws', author: 'Plato', cited: { bookId: 'plato-laws', pageId: 40 } };
    const other = { title: 'Ethics', author: 'Aristotle', cited: null };
    const doc   = bookDocument(ORIGIN, book(), page({
      blocks: [
        { label: 'Text', html: '<p>Text<sup>1</sup></p>' },
        { label: 'Footnote', html: '<p><sup>1</sup> Plato, Laws 739.</p>', citations: [laws, other, laws] },
      ],
    }));

    expect(citedWorks(page({ blocks: [{ label: 'Footnote', html: '', citations: [laws, other, laws] }] })))
      .toEqual([{ href: '/books/plato-laws/pages/40', label: 'Laws — Plato' }]);
    expect(doc.body).toContain('<h2>Works cited on this page</h2><ul><li><a href="/books/plato-laws/pages/40">');
  });

  it('gives the page the language of the book', () => {
    const html = renderDocument('<html lang="en"><head><title>x</title></head><body><div id="root"></div></body></html>',
                                bookDocument(ORIGIN, book({ language: 'la' })));

    expect(html).toContain('<html lang="la">');
    expect(renderDocument(TEMPLATE, bookDocument(ORIGIN, book({ language: 'la' })))).toContain('<html lang="la">');
    expect(renderDocument(TEMPLATE, bookDocument(ORIGIN, book({ language: null })))).toContain('<html>');
  });

  it('names its authors as they are said, not in a catalogue\'s form', () => {
    const doc = bookDocument(ORIGIN, book({
      author:  'Braulio, Saint, Bishop of Zaragoza, approximately 585-651',
      authors: [{ id: '9', name: 'Braulio, Saint, Bishop of Zaragoza, approximately 585-651' }],
    }));

    expect(doc.title).toBe('Politics - Saint Braulio, Bishop of Zaragoza');
    expect(doc.description).toBe('Politics, by Saint Braulio, Bishop of Zaragoza, 104 pages.');
  });

  it('escapes what it is given', () => {
    const doc = bookDocument(ORIGIN, book({ title: '<script>alert(1)</script>' }));
    expect(doc.body).not.toContain('<script>');
  });
});

describe('authorName', () => {
  it('reads a catalogue\'s form of a name as the name is said', () => {
    expect(authorName('Pohle, Joseph, 1852-1922')).toBe('Joseph Pohle');
    expect(authorName('Church, R. W. (Richard William), 1815-1890')).toBe('R. W. Church');
    expect(authorName('La Barre, Laurent-René de, 1558-1605')).toBe('Laurent-René de La Barre');
    expect(authorName('Lepin, Marius, b. 1870')).toBe('Marius Lepin');
    expect(authorName('Braulio, Saint, Bishop of Zaragoza, approximately 585-651')).toBe('Saint Braulio, Bishop of Zaragoza');
    expect(authorName('Fulgentius, of Ruspe, Saint, 468-533')).toBe('Saint Fulgentius of Ruspe');
    expect(authorName('Pius XI, Pope, 1857-1939')).toBe('Pope Pius XI');
    expect(authorName('Eleca, Bishop of Zaragoza, active 9th century')).toBe('Eleca, Bishop of Zaragoza');
  });

  it('leaves alone a name that is not in that form, or that it cannot tell is', () => {
    expect(authorName('Joseph Pohle')).toBe('Joseph Pohle');
    expect(authorName('William F. Obering, S.J.')).toBe('William F. Obering, S.J.');
    expect(authorName('The Rev. Wilfrid Lescher, O.P.')).toBe('The Rev. Wilfrid Lescher, O.P.');
    expect(authorName('Guntherus, Cisterciensis, approximately 1150-approximately 1220')).toBe('Guntherus, Cisterciensis');
    expect(authorName('')).toBe('');
  });
});

describe('the home and categories pages', () => {
  const groups = [{ name: 'Subject', categories: [{ id: '7', name: 'Ethics', bookCount: 12 }] }];

  it('lists the top categories, the ways to browse and the books cited most on the home page', () => {
    const doc = homeDocument(ORIGIN, { groups, mostCited: [{ id: 'plato-laws', title: 'Laws', author: 'Plato' }] });

    expect(doc.body).toContain('<a href="/categories/7">Ethics</a> (12)');
    expect(doc.body).toContain('<a href="/categories?group=school%20of%20thought">By school of thought</a>');
    expect(doc.body).toContain('<h2>Most cited</h2><ul><li><a href="/books/plato-laws">Laws</a>');
  });

  it('lists every group\'s categories, and a category\'s books and other categories', () => {
    const doc = categoryDocument(ORIGIN, {
      id: '7', name: 'Ethics', group: 'Subject', description: '', parentId: '3', parentName: 'Philosophy',
    }, [{ id: 'aristotle-politics', title: 'Politics', author: 'Aristotle' }], 12,
                                 [{ id: '9', name: 'Ancient', group: 'Era', bookCount: 4 }]);

    expect(categoriesDocument(ORIGIN, groups).body).toContain('<h2>Subject</h2>');
    expect(doc.title).toBe('Ethics - Subject - Tela Lucis');
    expect(doc.canonicalUrl).toBe(`${ ORIGIN }/categories/7`);
    expect(doc.description).toBe('12 books in Ethics: Politics');
    expect(doc.body).toContain('<a href="/categories?group=subject">Subject</a> · <a href="/categories/3">Philosophy</a>');
    expect(doc.body).toContain('<h2>Books (12)</h2>');
    expect(doc.body).toContain('<a href="/categories/9">Ancient</a> (4)');
  });
});

describe('openBooksDocument', () => {
  it('is not indexed, has no canonical URL, and links each book', () => {
    const doc = openBooksDocument([
      { id: 'a', title: 'A', author: 'X' }, { id: 'b c', title: 'B', author: '' },
    ]);

    expect(doc.index).toBe(false);
    expect(doc.canonicalUrl).toBe(null);
    expect(doc.body).toContain('<a href="/books/b%20c">B</a>');
  });
});

describe('renderDocument', () => {
  it('puts the head tags in place of the title, and the content in #root', () => {
    const html = renderDocument(TEMPLATE, openBooksDocument([{ id: 'a', title: 'A $& B', author: 'X' }]));

    expect(html).not.toContain('<title>Books</title>');
    expect(html).toContain('<title>A $&amp; B</title>');
    expect(html).toContain('<meta name="robots" content="noindex,follow">');
    expect(html).not.toContain('rel="canonical"');
    expect(html).toContain('<div id="root"><main>');
  });

  it('keeps JSON-LD from closing its script', () => {
    const html = renderDocument(TEMPLATE, bookDocument(ORIGIN, book({ title: '</script><b>' })));
    expect(html).toMatch(/<script type="application\/ld\+json">[^<]*\\u003c\/script\\u003e/);
  });
});

describe('a book page\'s initial data and preloads', () => {
  it('gives the book as the path opens it, and the page when the path has one', () => {
    expect(bookInitialData({ bookId: 'b', pageId: 3 }, { id: 'b' }, { pageNumber: 3 })).toEqual({
      book: { bookId: 'b', pageId: 3, data: { id: 'b' } },
      page: { bookId: 'b', pageId: 3, data: { pageNumber: 3 } },
    });
    expect(bookInitialData({ bookId: 'b', volume: 2, pageId: undefined }, { id: 'b' }, null))
      .toEqual({ book: { bookId: 'b', volume: 2, data: { id: 'b' } } });
  });

  it('keeps the data from closing its script', () => {
    const html = renderDocument(TEMPLATE, {
      ...bookDocument(ORIGIN, book({})),
      initialData: bookInitialData({ bookId: 'b' }, { title: '</script><b>' }, null),
    });
    expect(html).toMatch(/<script type="application\/json" id="initial-data">[^<]*\\u003c\/script\\u003e/);
  });

  it('preloads the counted pages and the page\'s citations, as the app asks for them', () => {
    expect(bookPreloads('a b', 2, 7)).toEqual([
      '/api/books/a%20b/pageOrder?volume=2', '/api/books/a%20b/pages/7/citations',
    ]);
    expect(bookPreloads('a', 1, undefined)).toEqual(['/api/books/a/pageOrder?volume=1']);

    const html = renderDocument(TEMPLATE, {
      ...bookDocument(ORIGIN, book({})), preloads: ['/api/books/a/pageOrder?volume=1&x=2'],
    });
    expect(html).toContain(
      '<link rel="preload" as="fetch" crossorigin="anonymous" href="/api/books/a/pageOrder?volume=1&amp;x=2">',
    );
  });
});

describe('robots.txt and the sitemaps', () => {
  it('disallows the admin panel and the API, and names the sitemap', () => {
    expect(robotsTxt(ORIGIN)).toContain('Disallow: /tl-admin\n');
    expect(robotsTxt(ORIGIN)).toContain(`Sitemap: ${ ORIGIN }/sitemap.xml`);
  });

  it('splits the pages into sitemaps of SITEMAP_SIZE', () => {
    expect(sitemapNames(SITEMAP_SIZE + 1)).toEqual(['books.xml', 'authors.xml', 'journals.xml', 'pages-1.xml', 'pages-2.xml']);
    expect(sitemapOf('pages-2.xml')).toEqual({ kind: 'pages', offset: SITEMAP_SIZE, limit: SITEMAP_SIZE });
    expect(sitemapOf('authors.xml')).toEqual({ kind: 'authors' });
    expect(sitemapOf('pages-0.xml')).toBe(null);
    expect(sitemapOf('other.xml')).toBe(null);
  });

  it('escapes URLs', () => {
    expect(urlsetXml(['https://e.org/a?b=1&c=2'])).toContain('<loc>https://e.org/a?b=1&amp;c=2</loc>');
    expect(urlsetXml([{ loc: 'https://e.org/b', lastmod: new Date('2026-10-05T12:00:00Z') }, { loc: 'https://e.org/c', lastmod: null }]))
      .toContain('<url><loc>https://e.org/b</loc><lastmod>2026-10-05</lastmod></url>\n<url><loc>https://e.org/c</loc></url>');
  });
});
