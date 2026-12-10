import { Kysely, sql } from 'kysely';

// Notes as index cards (see core/note_cards.ts): each note's card id, given
// it when it's made and never changed (moved to another folder, it keeps
// it): its folder's card code, and the next number of that folder's
// ("THEO-14"; "ROOT-3" in none). A folder's card code is made from its name
// when it's made (note_folder_code: "Theology" "THEO", "Natural Law" "NL"),
// unique among the reader's folders and the card ids they've had; they may
// change it. The numbers given in each folder (and in none) are counted in
// note_card_counters, apart from the folders, so counting doesn't change
// them (their sync log, their updated_at). Notes printed as cards are kept
// in note_prints with a hash of what they said, to tell those changed since
// (see contentHashSql in model/notes.ts). The notes and folders there are
// given their codes and ids in order of making, their triggers held off, so
// none is changed or synced again.
export async function up(db: Kysely<unknown>): Promise<void> {
  await sql`alter table note_folders add column card_code text`.execute(db);
  await sql`alter table notes add column card_id text`.execute(db);

  await sql`create table note_card_counters (
    user_id bigint not null references users (id) on delete cascade,
    folder_id bigint references note_folders (id) on delete cascade,
    next_number integer not null
  )`.execute(db);
  await sql`create unique index note_card_counters_folder_idx
    on note_card_counters (user_id, coalesce(folder_id, 0))`.execute(db);

  await sql`create table note_prints (
    note_id bigint primary key references notes (id) on delete cascade,
    printed_at timestamptz not null default now(),
    content_hash text not null
  )`.execute(db);

  // A folder's card code: its name's first four letters (one word), or its
  // words' initials (up to four; the small words left out, "An Essay on the
  // Development..." "EDCD"), in capitals; numbered on where the reader has
  // it already, as a folder's or in a card id
  await sql`create function note_folder_code(folder_name text, owner bigint) returns text
    language plpgsql as $$
    declare
      all_words text[] := array_remove(regexp_split_to_array(upper(folder_name), '[^[:alnum:]]+'), '');
      words     text[] := array(select w from unnest(all_words) as w where w not in (
        'A', 'AN', 'THE', 'OF', 'ON', 'IN', 'AND', 'TO', 'FOR', 'BY', 'WITH', 'AT', 'OR',
        'DE', 'LA', 'LE', 'LES', 'ET', 'DU', 'DES', 'IL', 'DI', 'DER', 'DIE', 'DAS', 'UND'));
      base      text;
      code      text;
      n         integer := 1;
    begin
      if coalesce(array_length(words, 1), 0) = 0 then
        words := all_words;
      end if;
      if coalesce(array_length(words, 1), 0) = 0 then
        base := 'F';
      elsif array_length(words, 1) = 1 then
        base := left(words[1], 4);
      else
        base := (select string_agg(left(w, 1), '') from unnest(words[1:4]) as w);
      end if;
      code := base;
      while code = 'ROOT'
        or exists (select 1 from note_folders where user_id = owner and card_code = code)
        or exists (select 1 from notes where user_id = owner and card_id like code || '-%') loop
        n    := n + 1;
        code := base || n;
      end loop;
      return code;
    end $$`.execute(db);

  await sql`create function note_folders_set_code() returns trigger language plpgsql as $$
    begin
      if new.card_code is null then
        new.card_code := note_folder_code(new.name, new.user_id);
      end if;
      return new;
    end $$`.execute(db);

  // A note's card id: its folder's code (ROOT for none) and the next number
  // counted there
  await sql`create function notes_set_card_id() returns trigger language plpgsql as $$
    declare
      code   text;
      number integer;
    begin
      if new.card_id is null then
        code := case when new.folder_id is null then 'ROOT'
          else (select card_code from note_folders where id = new.folder_id) end;
        insert into note_card_counters (user_id, folder_id, next_number)
          values (new.user_id, new.folder_id, 2)
          on conflict (user_id, (coalesce(folder_id, 0)))
            do update set next_number = note_card_counters.next_number + 1
          returning next_number - 1 into number;
        new.card_id := coalesce(code, 'ROOT') || '-' || number;
      end if;
      return new;
    end $$`.execute(db);

  // the folders and notes there, in order of making, unchanged otherwise
  await sql`alter table note_folders disable trigger user`.execute(db);
  await sql`alter table notes disable trigger user`.execute(db);
  await sql`do $$
    declare f record;
    begin
      for f in select id, name, user_id from note_folders order by created_at, id loop
        update note_folders set card_code = note_folder_code(f.name, f.user_id) where id = f.id;
      end loop;
    end $$`.execute(db);
  await sql`update notes n set card_id = coalesce(f.card_code, 'ROOT') || '-' || numbered.number
    from (select id, row_number() over (partition by user_id, folder_id order by created_at, id) as number
      from notes) numbered
    left join notes m on m.id = numbered.id
    left join note_folders f on f.id = m.folder_id
    where n.id = numbered.id`.execute(db);
  await sql`insert into note_card_counters (user_id, folder_id, next_number)
    select user_id, folder_id, count(*) + 1 from notes group by user_id, folder_id`.execute(db);
  await sql`alter table note_folders enable trigger user`.execute(db);
  await sql`alter table notes enable trigger user`.execute(db);

  await sql`alter table note_folders alter column card_code set not null`.execute(db);
  await sql`alter table notes alter column card_id set not null`.execute(db);
  await sql`create unique index note_folders_card_code_idx on note_folders (user_id, card_code)`.execute(db);
  await sql`create unique index notes_card_id_idx on notes (user_id, card_id)`.execute(db);

  await sql`create trigger note_folders_set_code before insert on note_folders
    for each row execute function note_folders_set_code()`.execute(db);
  await sql`create trigger notes_set_card_id before insert on notes
    for each row execute function notes_set_card_id()`.execute(db);
}

export async function down(db: Kysely<unknown>): Promise<void> {
  await sql`drop trigger notes_set_card_id on notes`.execute(db);
  await sql`drop trigger note_folders_set_code on note_folders`.execute(db);
  await sql`drop function notes_set_card_id()`.execute(db);
  await sql`drop function note_folders_set_code()`.execute(db);
  await sql`drop function note_folder_code(text, bigint)`.execute(db);
  await sql`drop table note_prints`.execute(db);
  await sql`drop table note_card_counters`.execute(db);
  await sql`alter table notes drop column card_id`.execute(db);
  await sql`alter table note_folders drop column card_code`.execute(db);
}
