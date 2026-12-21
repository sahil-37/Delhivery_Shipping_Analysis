-- The planning table: demand, supply and service for every region and day.
CREATE OR REPLACE TABLE region_day AS
WITH demand AS (
    SELECT
        city, region_id, day,
        count(*)                                                                 AS packages,
        count(*) FILTER (WHERE delivered_at <= accepted_at + INTERVAL 4 HOUR)    AS within_4h,
        count(*) FILTER (WHERE delivered_at::DATE = day)                         AS same_day,
        median(date_diff('minute', accepted_at, delivered_at)) / 60.0            AS median_hours
    FROM deliveries GROUP BY ALL
), supply AS (
    SELECT city, region_id, day, count(*) AS couriers,
           -- whole minutes, so the result does not depend on the order rows are added
           sum(round(hours * 60)::BIGINT) / count(hours) / 60.0 AS courier_hours
    FROM courier_day GROUP BY ALL
)
SELECT city, region_id, day, packages, couriers, within_4h, same_day,
       round(median_hours, 3) AS median_hours, round(courier_hours, 3) AS courier_hours
FROM demand JOIN supply USING (city, region_id, day)
ORDER BY city, region_id, day;
