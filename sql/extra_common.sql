-- Alternative timings of the motor GCS score before the landmark.
create temp table motors2 as
select id, min(v) filter (where minute < 360) as motor_min,
       last(v order by minute, v) filter (where minute < 360) as motor_last
from mgcs group by id;
