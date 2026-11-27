-- Documented chronic conditions from hospital ICD codes of the index admission.
create temp table history as
select s.stay_id::bigint id,
max(regexp_matches(icd_code,'^J4[1-4]|^49[126]')::int) copd,
max(regexp_matches(icd_code,'^I50|^428')::int) hf,
max(regexp_matches(icd_code,'^I48|^4273')::int) af,
max(regexp_matches(icd_code,'^E1[013]|^250')::int) dm
from icustays s join diagnoses_icd d on d.hadm_id=s.hadm_id join features f on f.id=s.stay_id::bigint group by s.stay_id;
