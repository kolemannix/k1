alter table grove_tree rename column permanent to natural;
alter table grove_tree add column anchor_x integer not null default 0;
alter table grove_tree add column anchor_y integer not null default 0;

update grove_tree set anchor_x = x, anchor_y = y where natural = 1;
update grove_tree
set expires = min(expires, born + 135000)
where natural = 0;

drop index grove_tree_expiry;
create index grove_tree_expiry on grove_tree (expires);
