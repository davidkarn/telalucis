// Where notes' images and files are kept (note_assets; see
// migrations/0053_rich_notes.ts): DigitalOcean Spaces (S3's API), private,
// when SPACES_REGION, SPACES_BUCKET, SPACES_KEY and SPACES_SECRET are set
// (and SPACES_ENDPOINT, for one other than https://<region>.digitaloceanspaces.com);
// else a folder (NOTE_ASSETS_DIR, ../data/note_assets when not set), for
// development. A file kept in Spaces is opened by a link signed for a few
// minutes; one in the folder, by the API sending it.
import { mkdir, readFile, rm, writeFile } from 'node:fs/promises';
import path from 'node:path';
import { DeleteObjectCommand, GetObjectCommand, PutObjectCommand, S3Client } from '@aws-sdk/client-s3';
import { getSignedUrl } from '@aws-sdk/s3-request-presigner';

// How long a signed link to a file in Spaces lasts
export const SIGNED_URL_SECONDS = 300;

// How a file is opened: by a link elsewhere, or from a file here
export type AssetOpening = { redirect: string } | { file: string };

export type AssetStore = {
  put: (key: string, data: Buffer, contentType: string) => Promise<void>,
  open: (key: string, contentType: string, fileName: string) => Promise<AssetOpening>,
  // the file's bytes (for an app that can't follow a signed link)
  read: (key: string) => Promise<Buffer>,
  delete: (key: string) => Promise<void>,
};

// A file's Content-Disposition: images shown, others downloaded, its name
// (ASCII, as a fallback, and in full)
export const dispositionOf = (contentType: string, fileName: string): string => {
  const kind  = contentType.startsWith('image/') ? 'inline' : 'attachment';
  const ascii = fileName.replace(/[^\x20-\x7E]|["\\]/g, '_');
  return fileName.length === 0
    ? kind
    : `${ kind }; filename="${ ascii }"; filename*=UTF-8''${ encodeURIComponent(fileName) }`;
};

const spacesStore = (env: Record<string, string | undefined>): AssetStore => {
  const bucket = env['SPACES_BUCKET']!;
  const client = new S3Client({
    region:      env['SPACES_REGION']!,
    endpoint:    env['SPACES_ENDPOINT'] ?? `https://${ env['SPACES_REGION'] }.digitaloceanspaces.com`,
    credentials: { accessKeyId: env['SPACES_KEY']!, secretAccessKey: env['SPACES_SECRET']! },
  });

  return {
    put: async(key, data, contentType) => {
      await client.send(new PutObjectCommand({
        Bucket: bucket, Key: key, Body: data, ContentType: contentType, ACL: 'private',
      }));
    },
    open: async(key, contentType, fileName) => ({
      redirect: await getSignedUrl(client, new GetObjectCommand({
        Bucket:                     bucket,
        Key:                        key,
        ResponseContentType:        contentType,
        ResponseContentDisposition: dispositionOf(contentType, fileName),
      }), { expiresIn: SIGNED_URL_SECONDS }),
    }),
    read: async(key) => {
      const got = await client.send(new GetObjectCommand({ Bucket: bucket, Key: key }));
      return Buffer.from(await got.Body!.transformToByteArray());
    },
    delete: async(key) => {
      await client.send(new DeleteObjectCommand({ Bucket: bucket, Key: key }));
    },
  };
};

const folderStore = (dir: string): AssetStore => {
  // a key's file, never outside the folder (keys are made here, but still)
  const fileOf = (key: string) => {
    const file = path.resolve(dir, key);
    if (!file.startsWith(path.resolve(dir) + path.sep)) {
      throw new Error(`Not an asset's key: ${ key }`);
    }
    return file;
  };

  return {
    put: async(key, data) => {
      await mkdir(path.dirname(fileOf(key)), { recursive: true });
      await writeFile(fileOf(key), data);
    },
    open:   async(key) => ({ file: fileOf(key) }),
    read:   (key) => readFile(fileOf(key)),
    delete: async(key) => {
      await rm(fileOf(key), { force: true });
    },
  };
};

// The store the environment sets up
export const assetStoreOf = (env: Record<string, string | undefined>): AssetStore => (
  ['SPACES_REGION', 'SPACES_BUCKET', 'SPACES_KEY', 'SPACES_SECRET'].every((k) => (env[k] ?? '').length > 0)
    ? spacesStore(env)
    : folderStore(env['NOTE_ASSETS_DIR'] ?? path.resolve(import.meta.dirname, '../../data/note_assets'))
);
