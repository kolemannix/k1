create table grove_tree (
  id integer primary key autoincrement,
  x integer not null check (x between 0 and 1600),
  y integer not null check (y between 0 and 900),
  species integer not null check (species between 0 and 5),
  seed integer not null,
  born integer not null,
  watered integer not null,
  expires integer not null,
  permanent integer not null check (permanent in (0, 1))
) strict;

create index grove_tree_position on grove_tree (x, y);
create index grove_tree_expiry on grove_tree (expires) where permanent = 0;

create table grove_total (
  species integer primary key,
  planted integer not null
) strict;

insert into grove_total (species, planted) values (0, 0), (1, 0), (2, 0), (3, 0), (4, 0), (5, 0);

create trigger grove_count_plant after insert on grove_tree when new.permanent = 0
begin
  update grove_total set planted = planted + 1 where species = new.species;
end;
