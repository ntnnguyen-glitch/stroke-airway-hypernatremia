-- Any tracheostomy-related device record (tube or mask) in chartevents 226732.
create temp table trach as
select id, min(minute) as trach_min from chart
where item = 226732 and regexp_matches(lower(raw), '(^|[^a-z])trach')
group by id;
