-- Plausible ranges and units; simultaneous duplicates are summarized by their median.
create temp table chem as
select id, k, m, median(v) as v from rawlab
where (k = 'cr' and u = 'mg/dl' and v between 0.1 and 30)
   or (k = 'glu' and u = 'mg/dl' and v between 25 and 1000)
   or (k = 'na' and u in ('meq/l', 'mmol/l') and v between 105 and 180)
group by id, k, m;
-- Baseline window [0, 6 h) after ICU admission; follow-up window [6 h, 48 h or ICU discharge].
-- The *_pre columns extend the baseline window to 6 h before admission (sensitivity analysis).
create temp table chemf as
select id,
  arg_min(v, m) filter (where k = 'cr' and m >= 0 and m < 360) as cr0,
  arg_min(v, m) filter (where k = 'glu' and m >= 0 and m < 360) as glu0,
  arg_min(v, m) filter (where k = 'na' and m >= 0 and m < 360) as na0,
  count(*) filter (where k = 'na' and m >= 0 and m < 360) as nna0,
  min(v) filter (where k = 'na' and m >= 0 and m < 360) as namin0,
  max(v) filter (where k = 'na' and m >= 0 and m < 360) as namax0,
  arg_min(v, m) filter (where k = 'cr' and m >= -360 and m < 360) as cr0_pre,
  arg_min(v, m) filter (where k = 'glu' and m >= -360 and m < 360) as glu0_pre,
  arg_min(v, m) filter (where k = 'na' and m >= -360 and m < 360) as na0_pre,
  min(v) filter (where k = 'na' and m >= -360 and m < 360) as namin0_pre,
  max(v) filter (where k = 'na' and m >= -360 and m < 360) as namax0_pre,
  max(v) filter (where k = 'na' and m >= 360) as namax1,
  arg_min(v, m) filter (where k = 'na' and m >= 360) as nafirst1,
  min(m) filter (where k = 'na' and m >= 360) as mfirst1,
  count(*) filter (where k = 'na' and m >= 360) as nna
from chem group by id;
