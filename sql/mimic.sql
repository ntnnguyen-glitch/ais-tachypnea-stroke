-- MIMIC-IV v3.1: index ICU stay for adults with a principal discharge diagnosis of acute ischemic stroke.
create temp table coded as select distinct hadm_id from diagnoses_icd
where seq_num=1 and ((icd_version=10 and starts_with(icd_code,'I63')) or
(icd_version=9 and regexp_matches(icd_code,'^43[34][0-9]1$')));
create temp table cohort as
with firsticu as (select * from icustays qualify row_number() over(partition by hadm_id order by intime,stay_id)=1),
x as (select i.stay_id as id,i.subject_id pid,i.intime, 0 as dxminute,p.anchor_age+year(a.admittime)-p.anchor_year as age,
p.gender='M' as male,1 as site,epoch(i.outtime-i.intime)/3600 los,epoch(a.dischtime-i.intime)/3600 hlos,
case when a.deathtime is not null then epoch(a.deathtime-i.intime)/3600 end dt,
a.hospital_expire_flag as death,(a.hospital_expire_flag=1 and a.deathtime is not null and a.deathtime<=i.outtime) as died_unit
from firsticu i join patients p using(subject_id) join admissions a using(hadm_id) join coded c using(hadm_id)
where p.gender in ('M','F') and a.hospital_expire_flag in (0,1))
select * from x where age>=18 and least(los,hlos)>0 qualify row_number() over(partition by pid order by intime,id)=1;
-- Charted pulse oximetry, respiratory rate, heart rate, systolic pressure, airway items and motor GCS, hours 0-12.
create temp table chart as
select c.id,epoch(ch.charttime::timestamp-c.intime)/60 as minute,ch.itemid::int as item,ch.value as raw,try_cast(ch.valuenum as double) as v
from chart_raw ch join cohort c on c.id=try_cast(ch.stay_id as bigint)
where ch.itemid in ('220045','220277','220210','220050','220179','223901','226732','223837','225277','223838','225592','223758','228687')
and ch.charttime::timestamp>=c.intime and ch.charttime::timestamp<c.intime+interval 12 hour;
create temp table vit as select id,floor(minute/60)::int h,
median(v) filter(where item=220277 and v between 50 and 100) spo,
median(v) filter(where item=220210 and v between 4 and 65) rr,
coalesce(median(v) filter(where item=220050 and v between 40 and 300),median(v) filter(where item=220179 and v between 40 and 300)) sbp,
median(v) filter(where item=220045 and v between 25 and 240) hr
from chart group by id,h;
create temp table motor as select id, first(v order by minute,v) as gcs from chart
where item=223901 and v between 1 and 6 and minute<360 group by id;
create temp table airway as
select id,minute startmin,minute endmin from chart where
 (item=226732 and regexp_matches(lower(raw),'endotracheal|trach(eostomy)? tube'))
 or (item in (223837,225592) and v between 3 and 13)
 or (item=225277 and v between 8 and 40)
 or (item=223838 and lower(raw) in ('oral','nasal','right lip','left lip','center','right','left'))
union all select c.id,epoch(p.starttime-c.intime)/60,epoch(coalesce(p.endtime,p.starttime)-c.intime)/60
from procedures p join cohort c on p.stay_id=c.id where p.itemid in (224385,225792)
and p.starttime<c.intime+interval 12 hour and coalesce(p.endtime,p.starttime)>=c.intime
and coalesce(p.statusdescription,'') not in ('Rewritten','Cancelled');
create temp table care_air as select id from cohort where false;
-- Oxygen delivery devices charted in hours 0-12 (any device other than none or nasal cannula = higher support).
create temp table o2 as select id, 1 as o2doc, max((lower(trim(raw)) not in ('none','nasal cannula'))::int) as o2high
from chart where item=226732 and raw is not null and trim(raw)<>'' group by id;
-- Documented limitation of life-sustaining treatment (DNR, DNI or comfort measures) in hours 0-12.
create temp table limits as select distinct id from chart where item in (223758,228687)
and regexp_matches(lower(raw),'dnr|dni|dnar|do not|comfort');
create temp table apache as select id, null::double as apache from cohort where false;
create temp table source_count as select count(*) as icu_stays from icustays;
