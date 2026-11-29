-- Creatinine, glucose and sodium from the lab table from 6 h before unit admission to 48 h after it.
-- Values before admission are used only for the pre-ICU baseline sensitivity analysis.
-- Revised results replace the original entry at the same offset.
create temp table rawlab as
select b.id, try_cast(l.labresultoffset as double) as m,
  case when l.labname = 'creatinine' then 'cr'
       when l.labname = 'sodium' then 'na'
       when l.labname = 'glucose' then 'glu' end as k,
  try_cast(l.labresult as double) as v, lower(trim(l.labmeasurenamesystem)) as u
from cohort b join labraw l on try_cast(l.patientunitstayid as bigint) = b.id
where l.labname in ('creatinine', 'sodium', 'glucose')
  and try_cast(l.labresultoffset as double) between -360 and least(b.los * 60, 2880)
qualify row_number() over (partition by b.id, l.labname, l.labresultoffset
  order by try_cast(l.labresultrevisedoffset as int) desc nulls last, try_cast(l.labid as bigint) desc) = 1;
