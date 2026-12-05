// Keeping watch on the research chat (chat_flags, users.chat_suspended_at;
// see migrations/0050_create_chat_flags.ts): flagging what a reader's message
// or its answer was stopped or marked for; the readers flagged, for the admin
// panel, with their flags; and suspending a reader's chat, or lifting it.
import { sql, type Kysely } from 'kysely';
import type { ChatFlagKind, Database } from '../api/database.ts';

// How much of the reader's message a flag keeps
const KEPT_CHARACTERS = 2000;

export type ChatFlag = {
  id: string, kind: ChatFlagKind, content: string, conversationId: string | null, createdAt: string,
};

// A reader flagged, with how many of each kind of flag, when last flagged,
// their messages in the last week, and their chat's suspension (null: none)
export type FlaggedReader = {
  userId: string, name: string, email: string,
  flags: Record<ChatFlagKind, number>, lastFlaggedAt: string, messagesThisWeek: number,
  suspendedAt: string | null, suspensionReason: string,
};

const flag = async(
  db: Kysely<Database>, f: { userId: string, conversationId: string | null, kind: ChatFlagKind, content: string },
): Promise<void> => {
  await db.insertInto('chat_flags')
    .values({ user_id: f.userId, conversation_id: f.conversationId, kind: f.kind, content: f.content.slice(0, KEPT_CHARACTERS) })
    .execute();
};

// The readers flagged, the latest flagged first (suspended: only those whose
// chat is suspended), a page of them, and how many there are
const findFlaggedReaders = async(
  db: Kysely<Database>, opts: { suspended: boolean, offset: number, length: number },
): Promise<{ items: FlaggedReader[], count: number }> => {
  const only = opts.suspended ? sql`u.chat_suspended_at is not null` : sql`true`;
  const rows = (await sql<{
    user_id: string, name: string, email: string, outside: number, leaked: number, uncited: number,
    too_fast: number, last_flagged_at: Date, messages: number, chat_suspended_at: Date | null,
    chat_suspension_reason: string, total: number,
  }>`
    select u.id::text as user_id, u.name, u.email,
      count(*) filter (where f.kind = 'outside')::int as outside,
      count(*) filter (where f.kind = 'leaked')::int as leaked,
      count(*) filter (where f.kind = 'uncited')::int as uncited,
      count(*) filter (where f.kind = 'too_fast')::int as too_fast,
      max(f.created_at) as last_flagged_at,
      (select count(*)::int from conversation_messages m join conversations c on c.id = m.conversation_id
        where c.user_id = u.id and m.role = 'user' and m.created_at > now() - interval '7 days') as messages,
      u.chat_suspended_at, u.chat_suspension_reason,
      count(*) over ()::int as total
    from chat_flags f
    join users u on u.id = f.user_id
    where ${ only }
    group by u.id
    order by max(f.created_at) desc, u.id
    offset ${ opts.offset } limit ${ opts.length }
  `.execute(db)).rows;

  return {
    count: rows[0]?.total ?? 0,
    items: rows.map((r) => ({
      userId:           r.user_id,
      name:             r.name,
      email:            r.email,
      flags:            { outside: r.outside, leaked: r.leaked, uncited: r.uncited, too_fast: r.too_fast },
      lastFlaggedAt:    r.last_flagged_at.toISOString(),
      messagesThisWeek: r.messages,
      suspendedAt:      r.chat_suspended_at?.toISOString() ?? null,
      suspensionReason: r.chat_suspension_reason,
    })),
  };
};

// A reader's latest flags, the latest first
const findReaderFlags = async(db: Kysely<Database>, userId: string, length: number): Promise<ChatFlag[]> => (
  (await db.selectFrom('chat_flags')
    .select(['id', 'kind', 'content', 'conversation_id', 'created_at'])
    .where('user_id', '=', userId)
    .orderBy('created_at', 'desc').orderBy('id', 'desc')
    .limit(length)
    .execute())
    .map((f) => ({
      id: f.id, kind: f.kind, content: f.content, conversationId: f.conversation_id,
      createdAt: f.created_at.toISOString(),
    }))
);

// A reader's chat suspension: undefined for no such reader, null for none
const findSuspension = async(
  db: Kysely<Database>, userId: string,
): Promise<{ suspendedAt: Date, reason: string } | null | undefined> => {
  const row = await db.selectFrom('users').select(['chat_suspended_at', 'chat_suspension_reason'])
    .where('id', '=', userId).executeTakeFirst();

  if (row === undefined) {
    return undefined;
  }
  else if (row.chat_suspended_at === null) {
    return null;
  }
  else {
    return { suspendedAt: row.chat_suspended_at, reason: row.chat_suspension_reason };
  }
};

// Suspend a reader's chat, with the reason they're shown (or lift it:
// reason null); whether there was such a reader
const setSuspension = async(db: Kysely<Database>, userId: string, reason: string | null): Promise<boolean> => {
  const result = await db.updateTable('users')
    .set(reason === null
      ? { chat_suspended_at: null, chat_suspension_reason: '' }
      : { chat_suspended_at: new Date(), chat_suspension_reason: reason })
    .where('id', '=', userId)
    .executeTakeFirst();
  return result.numUpdatedRows > 0n;
};

export const ChatFlagQueries = { findFlaggedReaders, findReaderFlags, findSuspension };
export const ChatFlagActions = { flag, setSuspension };
