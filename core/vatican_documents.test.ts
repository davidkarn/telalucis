import { describe, expect, it } from '@jest/globals';
import {
  documentBookId, documentPages, documentPaths, documentTitle, isLatinDocument, uniqueDocuments,
  vaticanDocument,
} from './vatican_documents.ts';

const AETERNI = '/content/leo-xiii/la/encyclicals/documents/hf_l-xiii_enc_04081879_aeterni-patris.html';

describe('vaticanDocument', () => {
  it('reads the pope, kind, year and first words from the address', () => {
    expect(vaticanDocument(AETERNI)).toEqual({
      path: AETERNI, pope: 'leo-xiii', kind: 'encyclicals', year: 1879, incipit: 'aeterni patris',
      kindName: 'Litterae encyclicae',
    });
  });

  it('reads a date written year first', () => {
    expect(vaticanDocument('/content/benedict-xv/la/bulls/documents/hf_ben-xv_bulls_19170527_providentissima-mater.html')?.year)
      .toBe(1917);
  });

  it("reads Pius IX's addresses, their kind first and their date last", () => {
    expect(vaticanDocument('/content/pius-ix/la/documents/allocutio-multiplices-inter-25-septembris-1865.html'))
      .toMatchObject({ pope: 'pius-ix', year: 1865, incipit: 'multiplices inter', kindName: 'Allocutio' });
  });

  it('gives null for an address without a date, or of another pope', () => {
    expect(vaticanDocument('/content/leo-xiii/la/letters/documents/hf_l-xiii_let_rerum.html')).toBeNull();
    expect(vaticanDocument('/content/pius-xii/la/encyclicals/documents/hf_p-xii_enc_29061943_mystici-corporis-christi.html'))
      .toBeNull();
  });
});

describe('documentPaths and uniqueDocuments', () => {
  it("finds an index's Latin documents, each once, the same one in two folders kept once", () => {
    const bull  = '/content/benedict-xv/la/bulls/documents/hf_ben-xv_bulls_19150810_incruentum-altaris.html';
    const const_ = '/content/benedict-xv/la/apost-constitutions/documents/hf_ben-xv_bulls_19150810_incruentum-altaris.html';
    const paths = documentPaths(`<a href="${ bull }">x</a><a href="${ const_ }">y</a><a href="${ bull }">x</a>
      <a href="/content/benedict-xv/it/bulls/documents/hf_ben-xv_bulls_19150810_incruentum-altaris.html">it</a>`);

    expect(paths).toEqual([const_, bull]);
    expect(uniqueDocuments(paths.map((p) => vaticanDocument(p)!)).map((d) => d.path)).toEqual([const_]);
  });
});

describe('documentTitle and documentBookId', () => {
  it('writes the first words as the page title does, then the kind', () => {
    const doc = vaticanDocument(AETERNI)!;
    expect(documentTitle(doc, 'Epistola Encyclica Aeterni Patris (die 4 Augusti ann. 1879)'))
      .toBe('Aeterni Patris. Litterae encyclicae');
    expect(documentTitle(doc, 'Leo XIII')).toBe('Aeterni patris. Litterae encyclicae');
    expect(documentBookId(doc)).toBe('leo-xiii-1879-aeterni-patris');
  });
});

describe('documentPages', () => {
  const page = (body: string) => `<html><head><title>t</title></head><body><div class="testo">
    <div class="translation-field"><span class="translation"><a href="/x">EN</a></span></div>
    ${ body }</div><!-- /TESTO --><p class="copyright">Copyright</p></body></html>`;

  it('gives headings, paragraphs with their notes as footnotes, and the Scripture cited', () => {
    const pages = documentPages('b', page(`
      <p align="center"><b>AETERNI PATRIS*</b></p>
      <p><b>Aeterni Patris</b> Unigenitus Filius docuit (Matth. XXVIII, 19) omnes gentes (1).</p>
      <p>Et Ecclesiam reliquit [2].</p>
      <hr />
      <p>*<i>A.S.S.</i>, vol. XII (1879), pp. 97-115.</p>
      <p>(1) Conc. Trid. sess. V.</p><p>(2) S. Thom., <i>Summa</i>, I, q. 1.</p>`));

    expect(pages).toHaveLength(1);
    expect(pages[0]!.printedPageNumber).toBe('');
    expect(pages[0]!.blocks.map((b) => [b.label, b.html])).toEqual([
      ['SectionHeader', '<b>AETERNI PATRIS*</b>'],
      ['Text', '<b>Aeterni Patris</b> Unigenitus Filius docuit (Matth. XXVIII, 19) omnes gentes<sup>1</sup>.'],
      ['Text', 'Et Ecclesiam reliquit<sup>2</sup>.'],
      ['Footnote', '<sup>*</sup> <i>A.S.S.</i>, vol. XII (1879), pp. 97-115.'],
      ['Footnote', '<sup>1</sup> Conc. Trid. sess. V.'],
      ['Footnote', '<sup>2</sup> S. Thom., <i>Summa</i>, I, q. 1.'],
    ]);
    expect(pages[0]!.blocks[1]!.citations.map((c) => [c.author, c.location])).toEqual([['Bible', '28, 19']]);
  });

  it('cuts long texts into pages, each with the notes marked in it', () => {
    const words = (n: number) => Array.from({ length: n }, () => 'verbum').join(' ');
    const pages = documentPages('b', page(`
      <p>${ words(1000) } (1)</p><p>${ words(600) }</p><p>${ words(100) } (2)</p>
      <hr /><p>(1) Prima.</p><p>(2) Secunda.</p><p>(3) Tertia.</p>`));

    expect(pages.map((p) => p.blocks.map((b) => b.label))).toEqual([
      ['Text', 'Text', 'Footnote'],
      ['Text', 'Footnote', 'Footnote'],
    ]);
    expect(pages[1]!.blocks.slice(1).map((b) => b.html)).toEqual(['<sup>2</sup> Secunda.', '<sup>3</sup> Tertia.']);
  });

  it('gives none for a page without a document', () => {
    expect(documentPages('b', '<html><body>Not found</body></html>')).toEqual([]);
  });
});

describe('isLatinDocument', () => {
  const pages = (html: string) => [{ pageNumber: 1, printedPageNumber: '', blocks: [
    { bbox: [0, 0, 0, 0] as [number, number, number, number], label: 'Text' as const, html, citations: [] },
  ] }];

  it('tells a short Latin letter from an Italian one', () => {
    expect(isLatinDocument(pages('Dilecti Filii, salutem et Apostolicam benedictionem. Vires vobis addat.'))).toBe(true);
    expect(isLatinDocument(pages('Il Santo Padre ha ricevuto la lettera della diocesi e per questo la benedice.'))).toBe(false);
  });
});
