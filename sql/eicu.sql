create temp table dxflags as
select patientunitstayid::bigint as id,
max((try_cast(diagnosisoffset as double)<360 and regexp_matches(d,'[|](copd|emphysema|acute copd exacerbation)([|]|$)'))::int) copd_d,
max((d like 'neurologic|disorders of vasculature|stroke|ischemic stroke%')::int) ais,
max((regexp_matches(code,'(^|, *)(431|I61)'))::int) ich,
max((d like 'neurologic|disorders of vasculature|stroke|hemorrhagic stroke|subarachnoid hemorrhage%' and not d like '%traumatic%')::int) sah,
max((d like '%trauma - cns|intracranial injury%')::int) tb,
max((d like '%trauma - cns|spinal cord injury|cervical%')::int) cerv,
max((d like '%trauma - cns|spinal cord injury|thoracic%' or d like '%trauma - cns|spinal cord injury|lumbar%')::int) tl,
max((regexp_matches(code,'(^|, *)(807\.[01]|860|861\.[23]|S22\.[45]|S27\.[0-3])') or d like '%trauma - chest|lung trauma%' or d like '%pneumothorax|traumatic%')::int) chest
from (select *,lower(diagnosisstring) d,coalesce(icd9code,'') code from diagnosis
where try_cast(diagnosisoffset as double) <720) t group by id;
create temp table cohort as
with x as (select p.patientunitstayid::bigint as id,p.uniquepid pid,p.patienthealthsystemstayid::bigint encounter,
p.hospitaldischargeyear::int yr,p.hospitalid::int site,
case when trim(p.age)='> 89' then 91 else try_cast(p.age as int) end as age,
(p.gender='Male') male, p.unitdischargeoffset::double/60 los,p.hospitaldischargeoffset::double/60 hlos,
case when p.hospitaldischargestatus='Expired' then p.hospitaldischargeoffset::double/60 end dt,
(p.hospitaldischargestatus='Expired')::int death,(p.unitdischargestatus='Expired') died_unit,
greatest(coalesce(f.copd_d,0),coalesce(ph.copd,0)) copd, coalesce(f.chest,0) chest,coalesce(f.cerv,0) cerv,coalesce(f.tl,0) tl,coalesce(f.tb,0) cotbi,
case when p.apacheadmissiondx='CVA, cerebrovascular accident/stroke' and f.ais=1 and f.ich=0 and f.sah=0 then 'AIS'
when (p.apacheadmissiondx like 'Hemorrhage/hematoma%' or p.apacheadmissiondx='CVA, cerebrovascular accident/stroke') and f.ich=1 and f.ais=0 and f.sah=0 and f.tb=0 then 'ICH'
when (p.apacheadmissiondx like 'Subarachnoid hemorrhage%' or p.apacheadmissiondx='CVA, cerebrovascular accident/stroke' or p.apacheadmissiondx like 'Hemorrhage/hematoma%') and f.sah=1 and f.ais=0 and f.ich=0 and f.tb=0 then 'SAH'
when (p.apacheadmissiondx like 'Head%trauma' or p.apacheadmissiondx like 'Head%trauma,%') and f.tb=1 then 'TBI'
when p.apacheadmissiondx='Seizures (primary-no structural brain disease)' then 'SEIZ'
when lower(p.apacheadmissiondx) like '%trauma%' and (f.cerv=1 or f.tl=1) then 'SCI' end dx
from patient p left join (select patientunitstayid::bigint id,1 copd from past where pasthistoryoffset::double<360 and lower(pasthistorypath) like '%/pulmonary/copd/%' group by 1) ph on ph.id=p.patientunitstayid::bigint left join dxflags f on f.id=p.patientunitstayid::bigint
where p.unitvisitnumber::int=1 and p.gender in ('Male','Female') and p.hospitaldischargestatus in ('Alive','Expired') and p.unitdischargestatus in ('Alive','Expired') and p.uniquepid is not null)
-- Stroke stays (first per patient) form the study cohort; the first non-stroke neurological stay per patient
-- (seizure, traumatic brain injury, spinal cord injury) is kept only to describe airway charting by hospital.
select * from x where dx in ('AIS','ICH','SAH','SEIZ','TBI','SCI') and age>=18 and least(los,hlos)>0 qualify row_number() over(partition by pid, dx in ('AIS','ICH','SAH') order by yr,encounter,id)=1;
create temp table pvs as
select c.id,floor(v.observationoffset::double/60)::int h,
median(try_cast(v.heartrate as double)) filter(where try_cast(v.heartrate as double) between 25 and 250) hr,
median(try_cast(v.sao2 as double)) filter(where try_cast(v.sao2 as double) between 50 and 100) spo,
median(try_cast(v.respiration as double)) filter(where try_cast(v.respiration as double) between 4 and 65) rr,
median(try_cast(v.systemicsystolic as double)) filter(where try_cast(v.systemicsystolic as double) between 40 and 300) sbp
from vp v join cohort c on v.patientunitstayid::bigint=c.id
where v.observationoffset::double>=0 and v.observationoffset::double<2880 group by c.id,h;
create temp table nvs as
select c.id,floor(v.observationoffset::double/60)::int h,median(try_cast(v.noninvasivesystolic as double)) sbp
from vaper v join cohort c on c.id=v.patientunitstayid::bigint where v.observationoffset::double>=0 and v.observationoffset::double<2880 and try_cast(v.noninvasivesystolic as double) between 40 and 300 group by c.id,h;
create temp table rec as
select c.id,v.respchartoffset::double as minute,trim(v.respchartvaluelabel) label,trim(v.respchartvalue) raw,
try_cast(replace(trim(v.respchartvalue),'%','') as double) val
from rch v join cohort c on c.id=v.patientunitstayid::bigint
where v.respchartoffset::double>=0 and v.respchartoffset::double<2880 and trim(v.respchartvaluelabel) in
('FiO2','FIO2 (%)','Set Fraction of Inspired Oxygen (FIO2)','Endotracheal Tube Placement','Secured at-ETT','Endotracheal Position at Lip','O2 Device','Retired O2 Device','Endotracheal Tube Placement Checked');
create temp table ox as select id,floor(minute/60)::int h,
median(case when val between .21 and 1 then 100*val else val end) fio
from rec where label in ('FiO2','FIO2 (%)','Set Fraction of Inspired Oxygen (FIO2)') and (val between 21 and 100 or val between .21 and 1) group by id,h;
create temp table vit as
select coalesce(p.id,n.id,o.id) id,coalesce(p.h,n.h,o.h) h,p.hr,p.spo,p.rr,coalesce(p.sbp,n.sbp) sbp,o.fio from pvs p full join nvs n using(id,h) full join ox o using(id,h);
create temp table mgcs as select c.id,v.nursingchartoffset::double as minute,try_cast(v.nursingchartvalue as double) v
from nurse v join cohort c on c.id=v.patientunitstayid::bigint where v.nursingchartcelltypevallabel='Glasgow coma score'
and v.nursingchartcelltypevalname='Motor' and v.nursingchartoffset::double>=0 and v.nursingchartoffset::double<1440
and try_cast(v.nursingchartvalue as double) between 1 and 6;
create temp table airway as
select c.id,v.respcarestatusoffset::double startmin,v.respcarestatusoffset::double endmin
from rc v join cohort c on c.id=v.patientunitstayid::bigint where v.airwaytype in ('Oral ETT','Nasal ETT','Tracheostomy','Double-Lumen Tube','Cricothyrotomy') and v.respcarestatusoffset::double>=0 and v.respcarestatusoffset::double<2880
union all select id,minute,minute from rec where
 (label in ('Secured at-ETT','Endotracheal Position at Lip') and val between 8 and 40)
 or (label='Endotracheal Tube Placement' and regexp_matches(lower(raw),'oral|nasal|lip|teeth|trach'))
 or (lower(label) in ('o2 device','retired o2 device') and lower(raw) in ('ett','trach mask/collar'))
 or (label='Endotracheal Tube Placement Checked' and raw='Y')
 or (label='Endotracheal Tube Placement' and lower(raw) in ('gum','left naris','stoma','right naris'))
union all select c.id,v.cplitemoffset::int,v.cplitemoffset::int from plan v join cohort c on c.id=v.patientunitstayid::bigint
where v.cplgroup='Airway' and starts_with(v.cplitemvalue,'Intubated/') and v.cplitemoffset::int>=0 and v.cplitemoffset::int<2880
union all select c.id,v.treatmentoffset::int,v.treatmentoffset::int from therapy v join cohort c on c.id=v.patientunitstayid::bigint
where lower(v.treatmentstring) like '%endotracheal intubation%' and v.treatmentoffset::int>=0 and v.treatmentoffset::int<2880;
