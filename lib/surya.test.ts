import { afterAll, beforeAll, describe, expect, it } from '@jest/globals';
import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';

const URL_OF = (name: string) => `https://archive.org/download/${ name }/${ name }.pdf`;

describe('eraseOcredPdf', () => {
  const before = process.env.SCHOLSHELF_DIR;
  let dir: string;
  let eraseOcredPdf: typeof import('./surya.ts').eraseOcredPdf;

  beforeAll(async() => {
    dir = await fs.mkdtemp(path.join(os.tmpdir(), 'scholshelf-'));
    // read when book_files.ts is loaded, so set before
    process.env.SCHOLSHELF_DIR = dir;
    ({ eraseOcredPdf }          = await import('./surya.ts'));
  });

  afterAll(async() => {
    if (before === undefined) {
      delete process.env.SCHOLSHELF_DIR;
    }
    else {
      process.env.SCHOLSHELF_DIR = before;
    }
    await fs.rm(dir, { recursive: true, force: true });
  });

  const addBook = async(name: string, results?: string) => {
    await fs.writeFile(path.join(dir, name + '.pdf'), '%PDF-');
    if (results !== undefined) {
      const folder = path.join(dir, 'results', 'surya', name);
      await fs.mkdir(folder, { recursive: true });
      await fs.writeFile(path.join(folder, 'results.json'), results);
    }
  };
  const pdfs = async() => (await fs.readdir(dir)).filter((f) => f.endsWith('.pdf')).sort();

  it("erases only the PDF of the book, and only when it's OCR'd", async() => {
    await addBook('done', '{"done":[{"text_lines":[]}]}');
    await addBook('cut_short', '{"cut_short":[{');
    await addBook('waiting');

    for (const name of ['done', 'cut_short', 'waiting']) {
      await eraseOcredPdf(URL_OF(name));
    }

    expect(await pdfs()).toEqual(['cut_short.pdf', 'waiting.pdf']);
    await expect(fs.access(path.join(dir, 'results/surya/done/results.json'))).resolves.toBeUndefined();
  });

  it('does nothing when the PDF is gone already', async() => {
    await expect(eraseOcredPdf(URL_OF('done'))).resolves.toBeUndefined();
  });
});
