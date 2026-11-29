-- Orders or infusions explicitly naming mannitol or hypertonic saline; nebulized, ophthalmic,
-- irrigation, topical, nasal and oral entries are not counted.
create temp table osmo as
with drugs as (
  select e.id, try_cast(m.drugstartoffset as double) as t, lower(m.drugname) as name,
         lower(coalesce(m.routeadmin, '')) as route
  from cohort e join med m on try_cast(m.patientunitstayid as bigint) = e.id
  where coalesce(lower(m.drugordercancelled), '') not in ('yes', 'y', 'true', '1')
    and try_cast(m.drugstartoffset as double) >= 0
    and try_cast(m.drugstartoffset as double) <= e.los * 60
  union all
  select e.id, try_cast(f.infusionoffset as double), lower(f.drugname), 'intravenous'
  from cohort e join inf f on try_cast(f.patientunitstayid as bigint) = e.id
  where try_cast(f.infusionoffset as double) between 0 and e.los * 60)
select id, min(t) as first_osmo from drugs
where (regexp_matches(name, 'mannitol')
       or (regexp_matches(name, 'sodium chloride|sod(i?um)? ?chlor|nacl|saline')
           and regexp_matches(name, '(^|[^0-9.])(3|7[.]5|23[.]4) *%|hypertonic')))
  and not regexp_matches(route || ' ' || name, 'inhal|nebul|ophth|intravitr|irrigat|topical|nasal|oral|sterile water for')
  and t <= 2880
group by id;
