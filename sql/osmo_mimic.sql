-- Recorded osmotic therapy (mannitol or hypertonic saline) from icu/inputevents.
create temp table osmo as
select c.id, min(epoch(i.starttime::timestamp - c.intime) / 60) as first_osmo
from cohort c join inputevents i on try_cast(i.stay_id as bigint) = c.id
where i.itemid in ('220962', '220988', '220989', '220990', '220991', '220992', '225161', '227531', '228341')
  and coalesce(lower(i.statusdescription), '') not in ('rewritten', 'cancelled')
  and try_cast(i.amount as double) > 0
  and i.starttime::timestamp <= c.outtime
  and coalesce(i.endtime::timestamp, i.starttime::timestamp) >= c.intime
  and epoch(i.starttime::timestamp - c.intime) / 60 <= 2880
group by c.id;
create temp table osmo_items as
select itemid, label from d_items
where itemid in (220962, 220988, 220989, 220990, 220991, 220992, 225161, 227531, 228341);
