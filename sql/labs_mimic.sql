-- Creatinine, glucose and sodium from hosp/labevents from 6 h before ICU admission to 48 h after it.
-- Values before admission are used only for the pre-ICU baseline sensitivity analysis.
create temp table rawlab as
select b.id, epoch(l.charttime::timestamp - b.intime) / 60 as m,
  case when l.itemid in ('50912', '52546') then 'cr'
       when l.itemid in ('50983', '52623') then 'na'
       when l.itemid in ('50931', '52569') then 'glu' end as k,
  try_cast(l.valuenum as double) as v, lower(trim(l.valueuom)) as u
from cohort b join labraw l
  on try_cast(l.subject_id as bigint) = b.pid
 and (l.hadm_id is null or try_cast(l.hadm_id as bigint) = b.hadm_id)
where l.itemid in ('50912', '52546', '50983', '52623', '50931', '52569')
  and l.charttime::timestamp between b.intime - interval 6 hour and least(b.outtime, b.intime + interval 48 hour);
