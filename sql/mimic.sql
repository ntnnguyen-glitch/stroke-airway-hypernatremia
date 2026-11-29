create temp table coded as
select hadm_id, max(case when seq_num=1 then
 case when regexp_matches(icd_code,'^I63|^43[34][0-9]1$') then 'AIS'
 when icd_code='431' or starts_with(icd_code,'I61') then 'ICH'
 when icd_code='430' or starts_with(icd_code,'I60') then 'SAH'
 when regexp_matches(icd_code,'^S06.*A$|^85[0-4]') then 'TBI'
 when regexp_matches(icd_code,'^G4[01]|^R569$|^345|^78039$') then 'SEIZ'
 when regexp_matches(icd_code,'^(S(14|24|34)[01].*A$|952[012]|806[0-5])') then 'SCI' end end) as dx,
 max(regexp_matches(icd_code,'^49[12]|^496$|^J4[1-4]')::int) as copd,
 max(regexp_matches(icd_code,'^S22[45].*A$|^S27[0-3].*A$|^807[01]|^860|^861[23]')::int) as chest,
 max(regexp_matches(icd_code,'^S14[01].*A$|^9520|^806[01]')::int) cerv,
 max(regexp_matches(icd_code,'^S(24|34)[01].*A$|^952[12]|^806[2-5]')::int) tl,
 max(regexp_matches(icd_code,'^S06.*A$|^85[0-4]')::int) cotbi
from diagnoses_icd group by hadm_id;
create temp table cohort as
with firsticu as (select * from icustays qualify row_number() over(partition by hadm_id order by intime,stay_id)=1),
x as (select i.stay_id as id,i.subject_id pid,i.hadm_id,i.intime,i.outtime, c.* exclude(hadm_id),p.anchor_age+year(a.admittime)-p.anchor_year as age,
p.gender='M' as male,1 as site,epoch(i.outtime-i.intime)/3600 los,epoch(a.dischtime-i.intime)/3600 hlos,
case when a.deathtime is not null then epoch(a.deathtime-i.intime)/3600 end dt,
a.hospital_expire_flag as death,(a.hospital_expire_flag=1 and a.deathtime is not null and a.deathtime<=i.outtime) as died_unit
from firsticu i join patients p using(subject_id) join admissions a using(hadm_id) join coded c using(hadm_id)
where dx in ('AIS','ICH','SAH') and p.gender in ('M','F') and a.hospital_expire_flag in (0,1))
select * from x where age>=18 and least(los,hlos)>0 qualify row_number() over(partition by pid order by intime,id)=1;
-- Keep observed pulse oximetry, total recorded respiration, systolic BP, support and motor GCS.
create temp table chart as
select c.id,epoch(ch.charttime::timestamp-c.intime)/60 as minute,ch.itemid::int as item,ch.value as raw,try_cast(ch.valuenum as double) as v
from chart_raw ch join cohort c on c.id=try_cast(ch.stay_id as bigint)
where ch.itemid in ('220045','220277','220210','220050','220179','223835','223901','226732','223837','225277','223838','225592')
and ch.charttime::timestamp>=c.intime and ch.charttime::timestamp<c.intime+interval 48 hour;
create temp table vit as select id,floor(minute/60)::int h,
median(v) filter(where item=220045 and v between 25 and 250) hr,
median(v) filter(where item=220277 and v between 50 and 100) spo,
median(v) filter(where item=220210 and v between 4 and 65) rr,
coalesce(median(v) filter(where item=220050 and v between 40 and 300),median(v) filter(where item=220179 and v between 40 and 300)) sbp,
median(case when v between .21 and 1 then 100*v else v end) filter(where item=223835 and (v between 21 and 100 or v between .21 and 1)) fio
from chart group by id,h;
create temp table mgcs as select id,minute,v from chart where item=223901 and v between 1 and 6;
create temp table airway as
select id,minute startmin,minute endmin from chart where 
 (item=226732 and regexp_matches(lower(raw),'endotracheal|trach(eostomy)? tube'))
 or (item in (223837,225592) and v between 3 and 13)
 or (item=225277 and v between 8 and 40)
 or (item=223838 and lower(raw) in ('oral','nasal','right lip','left lip','center','right','left'))
union all select c.id,epoch(p.starttime-c.intime)/60,epoch(coalesce(p.endtime,p.starttime)-c.intime)/60
from procedures p join cohort c on p.stay_id=c.id where p.itemid in (224385,225792)
and p.starttime<c.intime+interval 48 hour and coalesce(p.endtime,p.starttime)>=c.intime
and coalesce(p.statusdescription,'') not in ('Rewritten','Cancelled');
