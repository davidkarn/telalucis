import { Kysely, sql } from 'kysely';

// The passages' vector index made of their embeddings quantized to a bit a
// dimension (binary_quantize: 128 bytes a passage, not 2 KB), searched by
// Hamming distance, the candidates it finds re-sorted by their embeddings'
// cosine distance (see findNearest in model/passage_search.ts): about a
// sixth of the full index's size (417 MB, not 2.6 GB, for 1M passages), so
// kept in memory by a small server, where adding a passage to the full one
// took a tenth of a second, reading it from disk. As good for the nearest
// ten, found of 808 candidates. Building it takes minutes with the memory to
// hold it, longer without; the full index is searched till it's built.
// Built by one process: workers share the memory it's built in through
// shared memory, of which a small server (or Docker) has too little.
// (if not exists: it may have been built by hand before)
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`set local maintenance_work_mem = '256MB'`.execute(db);
  await sql`set local max_parallel_maintenance_workers = 0`.execute(db);
  await sql`create index if not exists passages_embedding_bits_idx on passages
    using hnsw ((binary_quantize(embedding)::bit(1024)) bit_hamming_ops)`.execute(db);
  await sql`drop index passages_embedding_idx`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`set local maintenance_work_mem = '256MB'`.execute(db);
  await sql`set local max_parallel_maintenance_workers = 0`.execute(db);
  await sql`create index passages_embedding_idx on passages
    using hnsw (embedding halfvec_cosine_ops)`.execute(db);
  await sql`drop index passages_embedding_bits_idx`.execute(db);
}
