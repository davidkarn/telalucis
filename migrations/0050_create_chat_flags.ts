import { Kysely, sql } from 'kysely';

// Keeping watch on the research chat (see core/chat_guardrails.ts): a flag
// for each thing a reader's message or its answer was stopped or marked for
// (chat_flags.kind: 'outside', a message off the collection answered by our
// own reply; 'leaked', an answer giving its instructions away, replaced;
// 'uncited', a long answer citing no passage, kept with a note; 'too_fast',
// a message refused for coming too soon after others), with the message's
// text, for an admin to look over; and a reader's chat suspended by an admin
// (users.chat_suspended_at, with the reason, shown to them), their messages
// refused till it's lifted.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`create table chat_flags (
    id bigserial primary key,
    user_id bigint not null references users (id) on delete cascade,
    conversation_id bigint references conversations (id) on delete set null,
    kind text not null check (kind in ('outside', 'leaked', 'uncited', 'too_fast')),
    content text not null default '',
    created_at timestamptz not null default now()
  )`.execute(db);

  await sql`create index chat_flags_user_idx on chat_flags (user_id, created_at desc)`.execute(db);
  await sql`create index chat_flags_created_idx on chat_flags (created_at desc)`.execute(db);

  await sql`alter table users
    add column chat_suspended_at timestamptz,
    add column chat_suspension_reason text not null default ''`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`alter table users drop column chat_suspended_at, drop column chat_suspension_reason`.execute(db);
  await sql`drop table chat_flags`.execute(db);
}
