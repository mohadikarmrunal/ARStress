-- Backend for the AR & Stress lab study (Supabase / PostgreSQL).
-- Run this once: Supabase dashboard -> SQL Editor -> New query -> paste everything -> Run.
--
-- How it works
--   * "participants" is your list of login codes. Each code has a treatment (A-D) and a session/time slot.
--     Make codes with:  select * from public.make_codes(40, 'Mon 12 Jan 09:00');   (balanced A-D, shuffled)
--     You can edit the slot or treatment in the Table Editor, or import a CSV from Excel.
--   * A participant types their code on the lab page. The page asks the database (function "login") for that
--     code's treatment and slot, and for its last save, so a session that broke off resumes where it stopped.
--   * The study page (GitHub Pages, lab.html) adds one row to "saves" after every step of the session and one at the end.
--     Rows are only ever added, never changed, so nothing that was saved can be overwritten.
--   * The page uses the public key. With the rules below, that key can ONLY check a code and add saves:
--     it cannot read, change or delete any data or the code list. Only you (signed in to Supabase) can.
--   * The views "sessions", "boards" and "vas" turn the saves into tables you can open and export
--     (Table Editor -> pick the view -> Export -> CSV, which opens in Excel).

-- 0. Participants (login codes) ------------------------------------------------------------
create table if not exists public.participants (
  code            text primary key check (code ~ '^[A-Z0-9]{4,12}$'),
  arm             text not null check (arm in ('A','B','C','D')),   -- A/C = AR, B/D = on-screen manual; A/B removed in Block 3
  slot            text,                                            -- session / time slot, free text
  block_minutes   numeric not null default 15 check (block_minutes between 1 and 20),
  note            text,
  created_at      timestamptz not null default now(),
  first_login_at  timestamptz,
  last_login_at   timestamptz,
  logins          int not null default 0
);
alter table public.participants enable row level security;          -- no policies: the public key can't see the list
revoke all on public.participants from anon, authenticated;

-- Helper: does a login code exist? Used only inside the saves rule. It lives in a schema the API
-- doesn't expose, so it can't be called from the internet.
create schema if not exists private;
revoke all on schema private from public;
grant usage on schema private to anon;
create or replace function private.code_exists(p_code text) returns boolean
language sql stable security definer set search_path = public as $$
  select exists (select 1 from public.participants where code = p_code);
$$;
revoke all on function private.code_exists(text) from public, authenticated;
grant execute on function private.code_exists(text) to anon;

-- 1. Raw saves -------------------------------------------------------------------------------
create table if not exists public.saves (
  id          bigint generated always as identity primary key,
  created_at  timestamptz not null default now(),
  sid         text not null check (sid ~ '^[A-Za-z0-9_-]{1,80}$'),        -- session id made by the page
  pid         text check (pid is null or char_length(pid) <= 80),        -- login code (empty for experimenter test runs)
  final       boolean not null default false,                            -- true = end of session
  data        jsonb not null check (pg_column_size(data) < 2000000)      -- everything the page recorded
);
create index if not exists saves_sid_idx on public.saves (sid, created_at desc);

alter table public.saves enable row level security;

drop policy if exists "page can add saves" on public.saves;
create policy "page can add saves" on public.saves
  for insert to anon with check (pid is null or private.code_exists(pid));
-- no select / update / delete policies: the public key can't read or change anything

revoke all on public.saves from anon, authenticated;
grant insert on public.saves to anon;

-- 2. Views for you (latest save per session, one row per board, one row per rating) ----------
create or replace view public.sessions with (security_invoker = true) as
select distinct on (sid)
  sid, pid, final as completed, created_at as last_saved,
  data->>'condition'     as condition,
  data->>'sessionStart'  as session_start,
  data->>'sessionEnd'    as session_end,
  data->>'slot'          as slot,
  jsonb_array_length(coalesce(data->'boards','[]'::jsonb)) as boards_done,
  (data->'questionnaires')::text as questionnaires,
  data
from public.saves
order by sid, final desc, (data->'lab'->>'step')::int desc nulls last, created_at desc, id desc;   -- furthest save per session

create or replace view public.boards with (security_invoker = true) as
select s.sid, s.pid, s.condition, s.completed, b.ord as row_no,
  (b.v->>'block')::int          as block,
  (b.v->>'board')::int          as board,
  b.v->>'family'                as family,
  (b.v->>'guidance')::boolean   as guidance,
  (b.v->>'start_s')::numeric    as start_s,
  (b.v->>'wait_s')::numeric     as wait_s,
  (b.v->>'time_s')::numeric     as time_s,
  (b.v->>'deadline_s')::numeric as deadline_s,
  (b.v->>'urgent')::boolean     as urgent,
  (b.v->>'timed_out')::boolean  as timed_out,
  (b.v->>'defects')::int        as defects,
  (b.v->>'found')::int          as found,
  (b.v->>'typed')::int          as typed,
  (b.v->>'miss')::int           as missed,
  (b.v->>'fa')::int             as false_alarms,
  (b.v->>'verdictCorrect')::boolean as verdict_correct,
  (b.v->>'earn')::numeric       as earn,
  (b.v->>'during_outage')::boolean as during_outage,
  b.v->>'truth'                 as truth,
  b.v->>'marks'                 as marks
from public.sessions s
cross join lateral jsonb_array_elements(coalesce(s.data->'boards','[]'::jsonb)) with ordinality as b(v, ord);

create or replace view public.vas with (security_invoker = true) as
select s.sid, s.pid, s.condition,
  (r.v->>'block')::int as block, r.v->>'tag' as tag, (r.v->>'v')::numeric as rating, (r.v->>'t')::numeric as t_ms
from public.sessions s
cross join lateral jsonb_array_elements(coalesce(s.data->'vas','[]'::jsonb)) as r(v);

revoke all on public.sessions, public.boards, public.vas from anon, authenticated;

create or replace view public.participant_status with (security_invoker = true) as
select p.code, p.arm, p.slot, p.block_minutes, p.logins, p.first_login_at, p.last_login_at,
  s.completed, s.last_saved, s.boards_done, s.sid
from public.participants p
left join lateral (select * from public.sessions x where x.pid = p.code order by x.last_saved desc limit 1) s on true
order by p.slot nulls last, p.code;
revoke all on public.participant_status from anon, authenticated;

-- 3. Login (called by the page) --------------------------------------------------------------
-- Returns the code's treatment, slot and block length, plus its last save (for resuming). Unknown code -> null.
create or replace function public.login(p_code text) returns jsonb
language plpgsql volatile security definer set search_path = public as $$
declare
  c text := upper(regexp_replace(coalesce(p_code,''), '[^A-Za-z0-9]', '', 'g'));
  p public.participants;
  last public.saves;
begin
  select * into p from public.participants where code = c;
  if not found then return null; end if;
  update public.participants
     set logins = logins + 1, last_login_at = now(), first_login_at = coalesce(first_login_at, now())
   where code = c;
  -- the save that got furthest (saves can arrive out of order)
  select * into last from public.saves where pid = c
   order by final desc, (data->'lab'->>'step')::int desc nulls last, created_at desc, id desc limit 1;
  return jsonb_build_object(
    'code', p.code, 'arm', p.arm, 'slot', p.slot, 'block_minutes', p.block_minutes, 'logins', p.logins + 1,
    'completed', coalesce(last.final, false),
    'resume', case when last.id is null or last.final then null else last.data end);
end $$;
revoke all on function public.login(text) from public, authenticated;
grant execute on function public.login(text) to anon;   -- intentionally public: the page logs codes in with it

-- 4. Making codes ----------------------------------------------------------------------------
-- Adds n new codes. Treatments come in shuffled blocks of four (A,B,C,D), so the groups stay balanced.
-- Codes use letters and digits that can't be confused (no 0/O, 1/I/L).
create or replace function public.make_codes(n int, p_slot text default null, p_minutes numeric default 15)
returns setof public.participants
language plpgsql volatile security definer set search_path = public as $$
declare
  alphabet constant text := 'ABCDEFGHJKMNPQRSTUVWXYZ23456789';
  arms text[] := '{}';
  i int; new_code text;
begin
  while coalesce(array_length(arms,1),0) < n loop
    arms := arms || (select array_agg(a order by random()) from unnest(array['A','B','C','D']) a);
  end loop;
  for i in 1..n loop
    loop
      new_code := (select string_agg(substr(alphabet, 1 + floor(random()*length(alphabet))::int, 1), '') from generate_series(1,6));
      exit when not exists (select 1 from public.participants where participants.code = new_code);
    end loop;
    return query insert into public.participants (code, arm, slot, block_minutes)
                 values (new_code, arms[i], p_slot, p_minutes) returning *;
  end loop;
end $$;
revoke all on function public.make_codes(int, text, numeric) from public, anon, authenticated;

-- 5. Keep storage small ----------------------------------------------------------------------
-- Every save holds the whole session so far, so per session only the two furthest saves
-- (plus the final one) are needed. Older ones are removed when a new save arrives.
create or replace function private.prune_saves() returns trigger
language plpgsql security definer set search_path = public as $$
begin
  if new.final then return null; end if;
  delete from public.saves s
   where s.sid = new.sid and not s.final
     and s.id not in (
       select x.id from public.saves x
        where x.sid = new.sid and not x.final
        order by (x.data->'lab'->>'step')::int desc nulls last, x.created_at desc, x.id desc
        limit 2);
  return null;
end $$;
revoke all on function private.prune_saves() from public, anon, authenticated;

drop trigger if exists saves_prune on public.saves;
create trigger saves_prune after insert on public.saves
  for each row execute function private.prune_saves();
