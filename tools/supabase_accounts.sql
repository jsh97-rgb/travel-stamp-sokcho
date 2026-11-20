-- Supabase > SQL Editor 에 붙여넣고 Run 하세요. (supabase_setup.sql 을 한 뒤, 한 번만)
-- 계정(pnp_users), 도감 방문 기록(pnp_visits), 도감 사진(pnp_photos) 표와 사진 저장소를 만듭니다.
-- 주의: 앱(서버)은 anon 키로 접속합니다. 이 키는 Render 환경 변수에만 넣고 화면·깃허브에 올리지 마세요.

create table if not exists public.pnp_users (
  id          text primary key,
  login_id    text not null unique,
  pw_hash     text not null default '',
  pw_salt     text not null default '',
  name        text not null,
  email       text not null default '',
  q_id        text not null default '',
  a_hash      text not null default '',
  provider    text not null default 'local',
  provider_id text not null default '',
  created_at  timestamptz not null default now()
);

create table if not exists public.pnp_visits (
  id          text primary key,
  user_id     text not null references public.pnp_users(id) on delete cascade,
  sigungu     text not null,
  source      text not null,            -- stamp(도장) / manual(직접 표시)
  trip        text not null default '',
  place       text not null default '',
  created_at  timestamptz not null default now()
);

create table if not exists public.pnp_photos (
  id          text primary key,
  user_id     text not null references public.pnp_users(id) on delete cascade,
  sigungu     text not null,
  path        text not null,            -- 저장소 안의 파일 이름
  url         text not null,            -- 화면에 보일 주소
  name        text not null default '',
  created_at  timestamptz not null default now()
);

alter table public.pnp_users  enable row level security;
alter table public.pnp_visits enable row level security;
alter table public.pnp_photos enable row level security;

-- 앱 서버(anon 키)가 표를 읽고, 쓰고, 지울 수 있게 허용. 로그인 확인은 앱 코드에서 합니다.
create policy "pnp users all"  on public.pnp_users  for all to anon using (true) with check (true);
create policy "pnp visits all" on public.pnp_visits for all to anon using (true) with check (true);
create policy "pnp photos all" on public.pnp_photos for all to anon using (true) with check (true);

-- 사진 저장소(버킷). 파일 이름은 추측하기 어려운 무작위 이름이에요.
insert into storage.buckets (id, name, public)
values ('travel-photos', 'travel-photos', true)
on conflict (id) do nothing;

create policy "photos read"   on storage.objects for select to anon using (bucket_id = 'travel-photos');
create policy "photos upload" on storage.objects for insert to anon with check (bucket_id = 'travel-photos');
create policy "photos delete" on storage.objects for delete to anon using (bucket_id = 'travel-photos');
