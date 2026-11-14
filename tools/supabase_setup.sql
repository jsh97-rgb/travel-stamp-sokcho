-- Supabase 대시보드 > SQL Editor 에 붙여넣고 Run 하세요. (한 번만)
create table if not exists public.trip_logs (
  id          bigint generated always as identity primary key,
  created_at  timestamptz not null default now(),
  trip_id     text    not null check (char_length(trip_id) between 4 and 40),
  stop_order  integer not null check (stop_order between 1 and 40),
  trip_stops  integer not null check (trip_stops between 1 and 40),
  place_id    text    not null check (char_length(place_id) between 1 and 40),
  hour        integer not null check (hour between 0 and 23),
  from_alt    integer not null check (from_alt in (0, 1))
);

alter table public.trip_logs enable row level security;

-- 앱(서버)이 쓰는 anon 키로 '추가'와 '조회'만 허용. 수정·삭제는 막힘.
create policy "anon can insert logs" on public.trip_logs for insert to anon with check (true);
create policy "anon can read logs"   on public.trip_logs for select to anon using (true);
