-- Size of the active courier roster each week, and how many days regulars work.
CREATE OR REPLACE TABLE courier_week AS
WITH w AS (
    SELECT city, courier_id, 26 - (DATE '2022-10-31' - day) // 7 AS week, count(DISTINCT day) AS days
    FROM courier_day GROUP BY ALL
)
SELECT city, week, count(*) AS couriers, sum(days) AS courier_days,
       count(*) FILTER (WHERE days >= 3) AS regulars,
       sum(days) FILTER (WHERE days >= 3) AS regular_days
FROM w WHERE week >= 1 GROUP BY ALL ORDER BY city, week;
