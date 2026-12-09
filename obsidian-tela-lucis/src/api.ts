// The Tela Lucis API, as the plugin uses it, by the reader's personal token
// (made on their account page): through Obsidian's requestUrl, which works
// on desktop and mobile alike, and isn't held to CORS.
import { requestUrl } from 'obsidian';
import type { NoteChanges, ServerFolder, ServerNote } from './core/types.ts';

export class ApiError extends Error {
  constructor(readonly status: number, message: string, readonly body: unknown) {
    super(message);
  }
}

// A change to a note, as PATCH /notes/:id takes it
export type NoteChange = {
  markdown?: string, title?: string, tags?: string[], folderId?: string | null, baseVersion?: number,
};

export class TelaLucisApi {
  // site: the site's address ("https://example.org"), its API under /api
  constructor(private readonly site: string, private readonly token: string) {}

  private async call<T>(method: string, path: string, body?: unknown): Promise<T> {
    const res  = await requestUrl({
      url:     `${ this.site.replace(/\/+$/, '') }/api${ path }`,
      method,
      headers: { Authorization: `Bearer ${ this.token }` },
      throw:   false,
      ...(body === undefined ? {} : { contentType: 'application/json', body: JSON.stringify(body) }),
    });
    const json = (() => {
      try {
        return res.text.length > 0 ? res.json as unknown : undefined;
      }
      catch {
        return undefined;
      }
    })();

    if (res.status >= 400) {
      const message = (json as { message?: unknown } | undefined)?.message;
      throw new ApiError(res.status, typeof message === 'string' ? message : `The site answered ${ res.status }`, json);
    }
    else {
      return json as T;
    }
  }

  changes(cursor: string): Promise<NoteChanges> {
    return this.call('GET', `/notes/changes?cursor=${ encodeURIComponent(cursor) }&limit=200`);
  }

  async folders(): Promise<ServerFolder[]> {
    return (await this.call<{ items: ServerFolder[] }>('GET', '/note-folders')).items;
  }

  createFolder(name: string, parentId: string | null): Promise<ServerFolder> {
    return this.call('POST', '/note-folders', { name, parentId });
  }

  createNote(note: { title: string, markdown: string, tags: string[], folderId: string | null }): Promise<ServerNote> {
    return this.call('POST', '/notes', note);
  }

  // The note as changed (its Markdown not given: see syncNote)
  updateNote(id: string, change: NoteChange): Promise<Omit<ServerNote, 'markdown'>> {
    return this.call('PATCH', `/notes/${ encodeURIComponent(id) }`, change);
  }

  async deleteNote(id: string): Promise<void> {
    await this.call('DELETE', `/notes/${ encodeURIComponent(id) }`).catch((e: unknown) => {
      if (!(e instanceof ApiError && e.status === 404)) {
        throw e;
      }
    });
  }

  // A file added to a note: its id
  async addFile(noteId: string, name: string, data: ArrayBuffer): Promise<{ id: string, contentType: string }> {
    const boundary = `----TelaLucis${ Math.random().toString(16).slice(2) }`;
    const head     = new TextEncoder().encode(`--${ boundary }\r\nContent-Disposition: form-data; name="file"; `
      + `filename="${ name.replace(/["\r\n]/g, '_') }"\r\nContent-Type: application/octet-stream\r\n\r\n`);
    const tail     = new TextEncoder().encode(`\r\n--${ boundary }--\r\n`);
    const body     = new Uint8Array(head.length + data.byteLength + tail.length);
    body.set(head, 0);
    body.set(new Uint8Array(data), head.length);
    body.set(tail, head.length + data.byteLength);

    const res = await requestUrl({
      url:         `${ this.site.replace(/\/+$/, '') }/api/notes/${ encodeURIComponent(noteId) }/assets`,
      method:      'POST',
      headers:     { Authorization: `Bearer ${ this.token }` },
      contentType: `multipart/form-data; boundary=${ boundary }`,
      body:        body.buffer,
      throw:       false,
    });
    if (res.status >= 400) {
      const message = (() => {
        try {
          return (res.json as { message?: string }).message;
        }
        catch {
          return undefined;
        }
      })();
      throw new ApiError(res.status, message ?? `The site answered ${ res.status }`, undefined);
    }
    else {
      return res.json as { id: string, contentType: string };
    }
  }

  // One of the reader's files: its bytes and type
  async file(id: string): Promise<{ data: ArrayBuffer, contentType: string }> {
    const res = await requestUrl({
      url:     `${ this.site.replace(/\/+$/, '') }/api/notes/assets/${ encodeURIComponent(id) }?direct=1`,
      headers: { Authorization: `Bearer ${ this.token }` },
      throw:   false,
    });
    if (res.status >= 400) {
      throw new ApiError(res.status, `Couldn't fetch file ${ id }: ${ res.status }`, undefined);
    }
    else {
      return { data: res.arrayBuffer, contentType: (res.headers['content-type'] ?? '').split(';')[0]!.trim() };
    }
  }
}
