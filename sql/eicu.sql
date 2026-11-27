-- eICU-CRD v2.0: first unit stay with a structured ischemic stroke diagnosis by hour 24 and no ICH/SAH flag.
create temp table dxflags as
select patientunitstayid::bigint as id,
max((d like 'neurologic|disorders of vasculature|stroke|ischemic stroke%')::int) ais,
max((regexp_matches(code,'(^|, *)(431|I61)'))::int) ich,
max((d like 'neurologic|disorders of vasculature|stroke|hemorrhagic stroke|subarachnoid hemorrhage%' and not d like '%traumatic%')::int) sah,
min(try_cast(diagnosisoffset as double)) filter(where d like 'neurologic|disorders of vasculature|stroke|ischemic stroke%') dxminute
from (select *,lower(diagnosisstring) d,coalesce(icd9code,'') code from diagnosis
where try_cast(diagnosisoffset as double) <=1440) t group by id;
create temp table cohort as
with x as (select p.patientunitstayid::bigint as id,p.uniquepid pid,p.patienthealthsystemstayid::bigint encounter,
p.hospitaldischargeyear::int yr,p.hospitalid::int site,
case when trim(p.age)='> 89' then 91 else try_cast(p.age as int) end as age,
(p.gender='Male') male, p.unitdischargeoffset::double/60 los,p.hospitaldischargeoffset::double/60 hlos,
case when p.hospitaldischargestatus='Expired' then p.hospitaldischargeoffset::double/60 end dt,
(p.hospitaldischargestatus='Expired')::int death,(p.unitdischargestatus='Expired') died_unit,
f.dxminute
from patient p left join dxflags f on f.id=p.patientunitstayid::bigint
where p.apacheadmissiondx='CVA, cerebrovascular accident/stroke' and f.ais=1 and f.ich=0 and f.sah=0 and p.unitvisitnumber::int=1 and p.gender in ('Male','Female') and p.hospitaldischargestatus in ('Alive','Expired') and p.unitdischargestatus in ('Alive','Expired') and p.uniquepid is not null)
select * from x where age>=18 and least(los,hlos)>0 qualify row_number() over(partition by pid order by yr,encounter,id)=1;
create temp table pvs as
select c.id,floor(v.observationoffset::double/60)::int h,
median(try_cast(v.heartrate as double)) filter(where try_cast(v.heartrate as double) between 25 and 240) hr,
median(try_cast(v.sao2 as double)) filter(where try_cast(v.sao2 as double) between 50 and 100) spo,
median(try_cast(v.respiration as double)) filter(where try_cast(v.respiration as double) between 4 and 65) rr,
median(try_cast(v.systemicsystolic as double)) filter(where try_cast(v.systemicsystolic as double) between 40 and 300) sbp
from vp v join cohort c on v.patientunitstayid::bigint=c.id
where v.observationoffset::double>=0 and v.observationoffset::double<720 group by c.id,h;
create temp table nvs as
select c.id,floor(v.observationoffset::double/60)::int h,median(try_cast(v.noninvasivesystolic as double)) sbp
from vaper v join cohort c on c.id=v.patientunitstayid::bigint where v.observationoffset::double>=0 and v.observationoffset::double<720 and try_cast(v.noninvasivesystolic as double) between 40 and 300 group by c.id,h;
create temp table rec as
select c.id,v.respchartoffset::double as minute,trim(v.respchartvaluelabel) label,trim(v.respchartvalue) raw,
try_cast(replace(trim(v.respchartvalue),'%','') as double) val
from rch v join cohort c on c.id=v.patientunitstayid::bigint
where v.respchartoffset::double>=0 and v.respchartoffset::double<720 and trim(v.respchartvaluelabel) in
('Endotracheal Tube Placement','Secured at-ETT','Endotracheal Position at Lip');
create temp table vit as select id,h,p.spo,p.rr,p.hr,coalesce(p.sbp,n.sbp) sbp from pvs p full join nvs n using(id,h);
create temp table motor as select c.id,first(try_cast(v.nursingchartvalue as double) order by v.nursingchartoffset::double,try_cast(v.nursingchartvalue as double)) as gcs
from nurse v join cohort c on c.id=v.patientunitstayid::bigint where v.nursingchartcelltypevallabel='Glasgow coma score' and v.nursingchartcelltypevalname='Motor'
and v.nursingchartoffset::double>=0 and v.nursingchartoffset::double<360 and try_cast(v.nursingchartvalue as double) between 1 and 6 group by c.id;
create temp table airway as
select c.id,v.respcarestatusoffset::double startmin,v.respcarestatusoffset::double endmin
from rc v join cohort c on c.id=v.patientunitstayid::bigint where v.airwaytype in ('Oral ETT','Nasal ETT','Tracheostomy','Double-Lumen Tube','Cricothyrotomy') and v.respcarestatusoffset::double>=0 and v.respcarestatusoffset::double<720
union all select id,minute,minute from rec where
 (label in ('Secured at-ETT','Endotracheal Position at Lip') and val between 8 and 40)
 or (label='Endotracheal Tube Placement' and regexp_matches(lower(raw),'oral|nasal|lip|teeth|trach'));
create temp table care_air as select distinct c.id from careplan t join cohort c on c.id=t.patientunitstayid::bigint where cplgroup='Airway' and starts_with(cplitemvalue,'Intubated/') and cplitemoffset::int between 0 and 719;
create temp table o2 as select id, null::int as o2doc, null::int as o2high from cohort where false;
-- Care-plan limitation of life-sustaining treatment recorded by hour 12.
create temp table limits as select distinct c.id from careplan t join cohort c on c.id=t.patientunitstayid::bigint
where t.cplgroup='Care Limitation' and t.cplitemvalue in ('Do not resuscitate','No intubation','No CPR','Comfort measures only')
and try_cast(t.cplitemoffset as int)<=720;
-- APACHE IV score (worst values of the first ICU day).
create temp table apache as select c.id, max(try_cast(a.apachescore as double)) as apache
from apache_raw a join cohort c on c.id=a.patientunitstayid::bigint
where a.apacheversion='IV' and try_cast(a.apachescore as double)>0 group by c.id;
create temp table source_count as select count(*) as icu_stays from patient;
