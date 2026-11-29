-- APACHE IV intubation flag (used only to describe airway charting by hospital) and the
-- earliest stroke diagnosis entry (used for a sensitivity analysis on diagnosis timing).
create temp table ap as
select patientunitstayid::bigint as id, max(try_cast(intubated as int)) as ap_intubated
from aps group by 1;
create temp table dx6 as
select patientunitstayid::bigint as id, min(try_cast(diagnosisoffset as double)) as dxmin
from diagnosis
where lower(diagnosisstring) like 'neurologic|disorders of vasculature|stroke%'
   or regexp_matches(coalesce(icd9code, ''), '(^|, *)(431|I61)')
group by 1;
create temp table analytic as
select f.*, l.* exclude (id), o.first_osmo, g.motor_min, g.motor_last, t.trach_min, a.ap_intubated, x.dxmin
from features f left join chemf l using (id) left join osmo o using (id)
left join motors2 g using (id) left join trach t using (id)
left join ap a using (id) left join dx6 x using (id);
create temp table source_count as select count(*) as icu_stays from patient;
