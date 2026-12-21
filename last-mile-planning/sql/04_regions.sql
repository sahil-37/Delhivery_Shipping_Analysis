-- Where each region is, for grouping neighbours.
CREATE OR REPLACE TABLE regions AS
SELECT city, region_id, round(median(lng), 4) AS lng, round(median(lat), 4) AS lat,
       count(*) AS packages, count(DISTINCT day) AS active_days
FROM deliveries GROUP BY ALL ORDER BY city, region_id;
