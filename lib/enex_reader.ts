// Reading an Evernote export (.enex) one note at a time, as it's read from
// its file, so an export of any size (its files are in it, in base64) is
// never all in memory: a note, with its files, at a time (see core/enex.ts).
//
//   <en-export>
//     <note>
//       <title>…</title> <content><![CDATA[<en-note>…</en-note>]]></content>
//       <created>20240305T101233Z</created> <updated>…</updated> <tag>…</tag>
//       <resource>
//         <data encoding="base64">…</data> <mime>image/png</mime>
//         <resource-attributes><file-name>a.png</file-name></resource-attributes>
//       </resource>
//     </note>
//   </en-export>
import { createReadStream } from 'node:fs';
import { SaxesParser } from 'saxes';
import { enexDateOf, type EnexNote, type EnexResource } from '../core/enex.ts';

type Building = {
  title: string[], content: string[], created: string[], updated: string[], tags: string[],
  resources: EnexResource[],
};

type BuildingResource = { data: string[], mime: string[], fileName: string[] };

const noteOf = (b: Building): EnexNote => ({
  title:     b.title.join('').trim(),
  content:   b.content.join(''),
  created:   enexDateOf(b.created.join('') || null),
  updated:   enexDateOf(b.updated.join('') || null),
  tags:      b.tags,
  resources: b.resources,
});

// The notes of the .enex file at `file`, in order
export async function* readEnex(file: string): AsyncGenerator<EnexNote> {
  const parser                          = new SaxesParser({ xmlns: false });
  const path: string[]                  = [];
  const ready: EnexNote[]               = [];
  let note: Building | null             = null;
  let resource: BuildingResource | null = null;
  let tag: string[] | null              = null;

  // where text read goes, by the element it's in: a file's data, type or
  // name, or a note's own title, content, times or tags (those of the
  // note's other parts, as its attributes, left out)
  const sink = (): string[] | null | undefined => {
    const at = path[path.length - 1] ?? '';

    if (note === null) {
      return null;
    }
    else if (resource !== null) {
      return ({ 'data': resource.data, 'mime': resource.mime, 'file-name': resource.fileName } as Record<string, string[]>)[at];
    }
    else if (path.length === 3) {
      return ({ title: note.title, content: note.content, created: note.created, updated: note.updated } as Record<string, string[]>)[at]
        ?? (at === 'tag' ? tag : null);
    }
    else {
      return null;
    }
  };

  const text = (t: string) => sink()?.push(t);

  parser.on('opentag', (el) => {
    path.push(el.name);
    if (el.name === 'note') {
      note = { title: [], content: [], created: [], updated: [], tags: [], resources: [] };
    }
    else if (el.name === 'resource' && note !== null) {
      resource = { data: [], mime: [], fileName: [] };
    }
    else if (el.name === 'tag' && note !== null) {
      tag = [];
    }
  });
  parser.on('text', text);
  parser.on('cdata', text);
  parser.on('closetag', (el) => {
    path.pop();
    if (el.name === 'note' && note !== null) {
      ready.push(noteOf(note));
      note = null;
    }
    else if (el.name === 'resource' && note !== null && resource !== null) {
      note.resources.push({
        data:     Buffer.from(resource.data.join('').replace(/\s+/g, ''), 'base64'),
        mime:     resource.mime.join('').trim().toLowerCase(),
        fileName: resource.fileName.join('').trim(),
      });
      resource = null;
    }
    else if (el.name === 'tag' && note !== null && tag !== null) {
      note.tags.push(tag.join(''));
      tag = null;
    }
  });

  for await (const chunk of createReadStream(file, { encoding: 'utf8' })) {
    parser.write(chunk as string);
    yield* ready.splice(0);
  }

  parser.close();
  yield* ready.splice(0);
}
