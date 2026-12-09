import { describe, expect, it } from '@jest/globals';
import { fileNameOf, fileTypeOf } from './note_files.ts';

const bytes = (...b: number[]) => Buffer.from([...b, 0, 0, 0, 0, 0, 0, 0, 0]);

describe('fileTypeOf', () => {
  it('tells the files taken by what they begin with', () => {
    expect(fileTypeOf(bytes(0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A))).toBe('image/png');
    expect(fileTypeOf(bytes(0xFF, 0xD8, 0xFF, 0xE0))).toBe('image/jpeg');
    expect(fileTypeOf(Buffer.from('GIF89a......'))).toBe('image/gif');
    expect(fileTypeOf(Buffer.from('RIFF\0\0\0\0WEBPVP8 '))).toBe('image/webp');
    expect(fileTypeOf(Buffer.from('%PDF-1.7\n'))).toBe('application/pdf');
  });

  it('takes no other file, whatever it\'s called', () => {
    expect(fileTypeOf(Buffer.from('<svg onload="alert(1)"></svg>'))).toBeUndefined();
    expect(fileTypeOf(Buffer.from('<html><script>alert(1)</script>'))).toBeUndefined();
    expect(fileTypeOf(Buffer.alloc(0))).toBeUndefined();
  });
});

describe('fileNameOf', () => {
  it('keeps a name on one line, not too long', () => {
    expect(fileNameOf(' a\nb\u0000.png ')).toBe('ab.png');
    expect(fileNameOf('x'.repeat(300))).toHaveLength(200);
  });
});
