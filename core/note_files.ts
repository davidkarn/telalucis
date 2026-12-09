// The files a reader can add to a note (from a vault synced, or later the
// editor): images and PDFs (as Evernote's kept: core/enex.ts), told by what
// they begin with, never by the type or name they're sent with. Pure.
import { MAX_FILE_BYTES } from './enex.ts';

export { MAX_FILE_BYTES };

// What a file's first bytes say it is, of those taken
const SIGNATURES: { type: string, at: number, bytes: number[] }[] = [
  { type: 'image/png', at: 0, bytes: [0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A] },
  { type: 'image/jpeg', at: 0, bytes: [0xFF, 0xD8, 0xFF] },
  { type: 'image/gif', at: 0, bytes: [0x47, 0x49, 0x46, 0x38] },
  { type: 'application/pdf', at: 0, bytes: [0x25, 0x50, 0x44, 0x46, 0x2D] },
];

const isWebp = (data: Buffer): boolean => (
  data.subarray(0, 4).toString('latin1') === 'RIFF' && data.subarray(8, 12).toString('latin1') === 'WEBP'
);

// A file's type, of those taken; undefined for any other
export const fileTypeOf = (data: Buffer): string | undefined => (
  isWebp(data)
    ? 'image/webp'
    : SIGNATURES.find((s) => s.bytes.every((b, i) => data[s.at + i] === b))?.type
);

// A file's name as kept: its own, on one line, not too long
export const fileNameOf = (raw: string): string => (
  [...raw].filter((c) => c.charCodeAt(0) > 0x1F && c.charCodeAt(0) !== 0x7F).join('').trim().slice(0, 200)
);
