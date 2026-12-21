create table plan (
  id integer primary key autoincrement,
  name text not null unique,
  is_main integer not null
) strict;

create table plan_note (
  id integer primary key autoincrement,
  plan_id integer not null,
  text text not null,
  created_at integer not null
) strict;
