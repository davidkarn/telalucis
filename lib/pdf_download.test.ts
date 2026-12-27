import { afterEach, beforeEach, describe, expect, it, jest } from '@jest/globals';
import fs from 'node:fs/promises';
import http from 'node:http';
import type { AddressInfo } from 'node:net';
import os from 'node:os';
import path from 'node:path';
import { checkPdf, downloadPdf } from './pdf_download.ts';

const PDF = '%PDF-1.4 a book';

type Reply = (res: http.ServerResponse) => void;

const status = (code: number): Reply => (res) => { res.writeHead(code).end(); };
const body   = (text: string): Reply => (res) => { res.end(text); };
// part of the file, then the connection dropped
const dropped: Reply = (res) => {
  res.writeHead(200, { 'Content-Length': 1000 });
  res.write('%PDF-', () => res.destroy());
};

describe('downloading PDFs', () => {
  let server: http.Server;
  let dir: string;
  let requests: number;
  let replies: Reply[];

  beforeEach(async() => {
    jest.spyOn(console, 'warn').mockImplementation(() => undefined);
    requests = 0;
    dir      = await fs.mkdtemp(path.join(os.tmpdir(), 'pdf-download-'));
    // the replies in turn, the last one again after
    server = http.createServer((_req, res) => {
      replies[Math.min(requests++, replies.length - 1)]!(res);
    });
    await new Promise<void>((resolve) => { server.listen(0, '127.0.0.1', resolve); });
  });

  afterEach(async() => {
    jest.restoreAllMocks();
    server.closeAllConnections();
    await new Promise((resolve) => { server.close(resolve); });
    await fs.rm(dir, { recursive: true, force: true });
  });

  const url      = () => `http://127.0.0.1:${ (server.address() as AddressInfo).port }/a.pdf`;
  const download = () => downloadPdf(url(), path.join(dir, 'a.pdf'), 1);
  const check    = () => checkPdf(url(), 1);

  it('tries again after a server error, a rate limit and a dropped connection', async() => {
    replies = [status(500), status(429), dropped, body(PDF)];
    await download();
    expect(requests).toBe(4);
    expect(await fs.readdir(dir)).toEqual(['a.pdf']);
    expect(await fs.readFile(path.join(dir, 'a.pdf'), 'utf8')).toBe(PDF);
  });

  it('gives up after the last try, leaving no file', async() => {
    replies = [status(503)];
    await expect(download()).rejects.toThrow('download failed: 503');
    expect(requests).toBe(5);
    expect(await fs.readdir(dir)).toEqual([]);
  });

  it('tries once when the file is restricted or not a PDF', async() => {
    replies = [status(403)];
    await expect(download()).rejects.toThrow('download failed: 403');
    replies = [body('<html>')];
    await expect(download()).rejects.toThrow('not a PDF');
    expect(requests).toBe(2);
    expect(await fs.readdir(dir)).toEqual([]);
  });

  it('checks a PDF from its start alone, trying again when the server fails', async() => {
    // a server that ignores Range, and never finishes sending the file
    const endless: Reply = (res) => { res.writeHead(200).write(PDF); };
    replies              = [status(500), endless];
    await check();
    expect(requests).toBe(2);
  });

  it('fails the check of a file that is restricted or not a PDF', async() => {
    replies = [status(403)];
    await expect(check()).rejects.toThrow('download failed: 403');
    replies = [body('<html>')];
    await expect(check()).rejects.toThrow('not a PDF');
    replies = [body('')];
    await expect(check()).rejects.toThrow('not a PDF');
    expect(requests).toBe(3);
  });
});
