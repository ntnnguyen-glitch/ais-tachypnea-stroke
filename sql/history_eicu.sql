-- Documented chronic conditions from past-history entries recorded by hour 12.
create temp table history as
select patientunitstayid::bigint id,
max((lower(pasthistorypath) like '%/copd/%')::int) copd,
max((lower(pasthistorypath) like '%/congestive heart failure/%')::int) hf,
max((lower(pasthistorypath) like '%/arrhythmias/atrial fibrillation%')::int) af,
max((lower(pasthistorypath) like '%dependent diabetes/%')::int) dm
from history_raw join features f on f.id=patientunitstayid::bigint where pasthistoryoffset::int<=720 group by patientunitstayid;
