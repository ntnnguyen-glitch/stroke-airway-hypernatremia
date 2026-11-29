create temp table analytic as
select f.*, l.* exclude (id), o.first_osmo, g.motor_min, g.motor_last, t.trach_min, null::int as ap_intubated, null::double as dxmin
from features f left join chemf l using (id) left join osmo o using (id)
left join motors2 g using (id) left join trach t using (id);
create temp table source_count as select count(*) as icu_stays from icustays;
