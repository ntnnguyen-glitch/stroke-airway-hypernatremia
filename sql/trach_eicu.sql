-- Any tracheostomy-related record: airway type, oxygen device or tube position at a stoma.
create temp table trach as
select id, min(t) as trach_min from (
  select c.id, v.respcarestatusoffset::double as t
  from rc v join cohort c on c.id = v.patientunitstayid::bigint
  where v.airwaytype = 'Tracheostomy' and v.respcarestatusoffset::double >= 0
  union all
  select id, minute from rec
  where (lower(label) in ('o2 device', 'retired o2 device') and lower(raw) = 'trach mask/collar')
     or (label = 'Endotracheal Tube Placement' and lower(raw) = 'stoma')
) t group by id;
