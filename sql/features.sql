-- One row per index stay: exposure, landmark data, covariates and outcomes.
create or replace table features as
with obs as (select id,count(*) filter(where spo>=94 and rr is not null) n,
count(*) filter(where spo is not null and rr is not null) paired
from vit where h<12 group by id),
burden as (select id,4*avg((rr>=22)::int) x,4*avg((rr>=24)::int) x24,avg(spo) spo,median(rr) rrmed
from vit where h<12 and spo>=94 and rr is not null group by id),
early as (select id,avg(hr) hr,avg(sbp) bp from vit where h<2 group by id),
air as (select distinct id from airway where startmin<720 and endmin>=0)
select c.id,c.site,least(c.age,91) age,c.male::int male,c.los,c.hlos,c.dt,c.death,c.died_unit,c.dxminute,m.gcs,coalesce(obs.n,0) n,obs.paired,b.x,b.x24,b.spo,b.rrmed,early.hr,early.bp,(a.id is not null)::int air,(a.id is not null or k.id is not null)::int broad_air,
o.o2doc,o.o2high,(l.id is not null)::int limit_care,ap.apache
from cohort c left join motor m using(id) left join obs using(id) left join burden b using(id) left join early using(id) left join air a using(id) left join care_air k using(id)
left join o2 o using(id) left join limits l using(id) left join apache ap using(id);
