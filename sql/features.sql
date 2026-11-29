create temp table vitals as select id,avg(hr) filter(where h<6) hr0,avg(sbp) filter(where h<6) bp0 from vit group by id;
create temp table motors as select id,first(v order by minute,v) filter(where minute<360) motor,
min(v) filter(where minute>=720 and minute<1440) motorlate from mgcs group by id;
create temp table airs as select id,max((startmin<360 and endmin>=0)::int) a6,
max((startmin<1440 and endmin>=0)::int) a24,
max((startmin<2880 and endmin>=1440)::int) a48 from airway group by id;
create temp table features as select c.id,c.site,c.dx,least(91,c.age) age,c.male,c.copd,c.los,c.hlos,c.dt,c.death,c.died_unit,
v.* exclude(id),m.* exclude(id),coalesce(a.a6,0) a6,coalesce(a.a24,0) a24,coalesce(a.a48,0) a48
from cohort c left join vitals v using(id) left join motors m using(id) left join airs a using(id);
