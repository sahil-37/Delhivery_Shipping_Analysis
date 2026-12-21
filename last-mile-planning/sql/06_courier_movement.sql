-- How often do couriers work in more than one region on the same day?
CREATE OR REPLACE TABLE courier_movement AS
SELECT city, count(*) AS courier_days,
       count(*) FILTER (WHERE regions > 1) AS multi_region_days
FROM (SELECT city, courier_id, day, count(DISTINCT region_id) AS regions
      FROM courier_day GROUP BY ALL)
GROUP BY city ORDER BY city;
