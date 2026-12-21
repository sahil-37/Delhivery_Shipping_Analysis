-- Of the couriers who worked a normal week (3+ days), how many still work N weeks later?
-- Weeks run Tuesday to Monday so the last one ends on the last day of data.
CREATE OR REPLACE TABLE courier_retention AS
WITH courier_week AS (
    SELECT city, courier_id, 26 - (DATE '2022-10-31' - day) // 7 AS week,
           count(DISTINCT day) AS days
    FROM courier_day GROUP BY ALL
), regulars AS (
    SELECT city, courier_id, week FROM courier_week WHERE days >= 3 AND week >= 1
), later AS (SELECT unnest([1, 2, 3, 4, 8]) AS weeks_later)
SELECT r.city, r.week, l.weeks_later,
       count(DISTINCT r.courier_id)                                    AS regulars,
       count(DISTINCT r.courier_id) FILTER (WHERE w.courier_id IS NOT NULL) AS still_working
FROM regulars r CROSS JOIN later l
LEFT JOIN courier_week w
       ON w.city = r.city AND w.courier_id = r.courier_id AND w.week = r.week + l.weeks_later
WHERE r.week + l.weeks_later <= 26
GROUP BY ALL ORDER BY 1, 2, 3;
