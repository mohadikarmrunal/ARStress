-- ARStress admin page (admin.html): sessions (time slots) and participant codes.
-- Run once in the Supabase SQL editor (already applied to the ARStress project).
--
-- Who is an admin: a Supabase Auth user (email + password, created in the dashboard under
-- Authentication -> Users -> Add user) whose id is listed in public.admins. Passwords are kept by
-- Supabase Auth (hashed); this file never sees them. Anyone else who manages to sign in gets nothing:
-- every admin function checks public.is_admin() first, and the tables stay closed to the page.

-- 1. Admins ------------------------------------------------------------------------------------
create table if not exists public.admins (
  user_id uuid primary key references auth.users(id) on delete cascade,
  email text,
  added_at timestamptz not null default now()
);
alter table public.admins enable row level security;
revoke all on public.admins from anon, authenticated;

create or replace function public.is_admin() returns boolean
language sql stable security definer set search_path = public as $$
  select exists (select 1 from public.admins where user_id = auth.uid());
$$;
revoke all on function public.is_admin() from public, anon;
grant execute on function public.is_admin() to authenticated;

-- 2. Sessions (time slots) -------------------------------------------------------------------
-- participants.slot holds the session's name; this table adds date/time, capacity and block length.
create table if not exists public.slots (
  slot text primary key,
  starts_at timestamptz,
  capacity int,
  block_minutes numeric not null default 15,
  note text,
  created_at timestamptz not null default now()
);
alter table public.slots enable row level security;
revoke all on public.slots from anon, authenticated;
insert into public.slots (slot, note)
  select distinct p.slot, 'created from existing codes' from public.participants p
  where p.slot is not null on conflict do nothing;

-- 3. Admin functions (page calls them with the admin's sign-in token) --------------------------
create or replace function public.admin_overview() returns jsonb
language plpgsql stable security definer set search_path = public as $$
begin
  if not public.is_admin() then raise exception 'not an admin' using errcode = '42501'; end if;
  return jsonb_build_object(
    'slots', coalesce((select jsonb_agg(to_jsonb(s) || jsonb_build_object(
                 'codes', (select count(*) from public.participants p where p.slot = s.slot),
                 'logged_in', (select count(*) from public.participants p where p.slot = s.slot and p.logins > 0),
                 'arms', (select jsonb_object_agg(a, (select count(*) from public.participants p where p.slot = s.slot and p.arm = a))
                          from unnest(array['A','B','C','D']) a))
               order by s.starts_at nulls last, s.slot) from public.slots s), '[]'::jsonb),
    'participants', coalesce((select jsonb_agg(to_jsonb(ps) || jsonb_build_object('note', p.note, 'created_at', p.created_at)
               order by ps.slot nulls last, p.created_at, ps.code)
               from public.participant_status ps join public.participants p on p.code = ps.code), '[]'::jsonb));
end $$;

create or replace function public.admin_save_slot(p_slot text, p_starts_at timestamptz default null,
  p_capacity int default null, p_block_minutes numeric default 15, p_note text default null, p_old_slot text default null)
returns void language plpgsql volatile security definer set search_path = public as $$
declare name text := nullif(trim(p_slot), '');
begin
  if not public.is_admin() then raise exception 'not an admin' using errcode = '42501'; end if;
  if name is null then raise exception 'the session needs a name'; end if;
  if p_old_slot is not null and p_old_slot <> name then                       -- rename: move its codes along
    insert into public.slots (slot, starts_at, capacity, block_minutes, note) values (name, p_starts_at, p_capacity, coalesce(p_block_minutes, 15), p_note);
    update public.participants set slot = name where slot = p_old_slot;
    delete from public.slots where slot = p_old_slot;
  else
    insert into public.slots (slot, starts_at, capacity, block_minutes, note) values (name, p_starts_at, p_capacity, coalesce(p_block_minutes, 15), p_note)
    on conflict (slot) do update set starts_at = excluded.starts_at, capacity = excluded.capacity,
      block_minutes = excluded.block_minutes, note = excluded.note;
  end if;
  -- codes nobody has used yet follow the session's block length
  update public.participants set block_minutes = coalesce(p_block_minutes, 15) where slot = name and logins = 0;
end $$;

create or replace function public.admin_delete_slot(p_slot text) returns void
language plpgsql volatile security definer set search_path = public as $$
begin
  if not public.is_admin() then raise exception 'not an admin' using errcode = '42501'; end if;
  if exists (select 1 from public.participants where slot = p_slot) then
    raise exception 'this session still has codes: move or delete them first';
  end if;
  delete from public.slots where slot = p_slot;
end $$;

-- New codes for a session. Treatments are balanced within the session: each new code gets the arm
-- (A-D) that the session has least of so far, ties broken at random.
create or replace function public.admin_make_codes(p_slot text, n int) returns setof public.participants
language plpgsql volatile security definer set search_path = public as $$
declare
  alphabet constant text := 'ABCDEFGHJKMNPQRSTUVWXYZ23456789';
  s public.slots; i int; new_code text; next_arm text;
begin
  if not public.is_admin() then raise exception 'not an admin' using errcode = '42501'; end if;
  select * into s from public.slots where slot = p_slot;
  if not found then raise exception 'unknown session %', p_slot; end if;
  if n < 1 or n > 100 then raise exception 'make between 1 and 100 codes at a time'; end if;
  for i in 1..n loop
    select a into next_arm from unnest(array['A','B','C','D']) a
      order by (select count(*) from public.participants p where p.slot = p_slot and p.arm = a), random() limit 1;
    loop
      new_code := (select string_agg(substr(alphabet, 1 + floor(random()*length(alphabet))::int, 1), '') from generate_series(1,6));
      exit when not exists (select 1 from public.participants where code = new_code);
    end loop;
    return query insert into public.participants (code, arm, slot, block_minutes)
                 values (new_code, next_arm, p_slot, s.block_minutes) returning *;
  end loop;
end $$;

create or replace function public.admin_move_code(p_code text, p_slot text) returns void
language plpgsql volatile security definer set search_path = public as $$
begin
  if not public.is_admin() then raise exception 'not an admin' using errcode = '42501'; end if;
  if p_slot is not null and not exists (select 1 from public.slots where slot = p_slot) then raise exception 'unknown session %', p_slot; end if;
  update public.participants set slot = p_slot,
    block_minutes = case when logins = 0 then coalesce((select block_minutes from public.slots where slot = p_slot), block_minutes) else block_minutes end
  where code = p_code;
end $$;

create or replace function public.admin_set_note(p_code text, p_note text) returns void
language plpgsql volatile security definer set search_path = public as $$
begin
  if not public.is_admin() then raise exception 'not an admin' using errcode = '42501'; end if;
  update public.participants set note = nullif(trim(p_note), '') where code = p_code;
end $$;

-- Only codes that were never used can be deleted (so no participant data is ever removed from here).
create or replace function public.admin_delete_code(p_code text) returns void
language plpgsql volatile security definer set search_path = public as $$
begin
  if not public.is_admin() then raise exception 'not an admin' using errcode = '42501'; end if;
  if exists (select 1 from public.participants where code = p_code and logins > 0)
     or exists (select 1 from public.saves where pid = p_code) then
    raise exception 'code % has been used: it is kept', p_code;
  end if;
  delete from public.participants where code = p_code;
end $$;

do $$ declare f text; begin
  foreach f in array array['admin_overview()', 'admin_save_slot(text,timestamptz,int,numeric,text,text)',
    'admin_delete_slot(text)', 'admin_make_codes(text,int)', 'admin_move_code(text,text)',
    'admin_set_note(text,text)', 'admin_delete_code(text)'] loop
    execute format('revoke all on function public.%s from public, anon', f);
    execute format('grant execute on function public.%s to authenticated', f);
  end loop;
end $$;
