-- One row per courier, region and day. Hours run from the first package accepted
-- to the last one delivered that same day.
CREATE OR REPLACE TABLE courier_day AS
SELECT
    city, region_id, courier_id, day,
    count(*)                    AS packages,
    count(DISTINCT aoi_id)      AS areas,
    date_diff('minute', min(accepted_at),
              max(delivered_at) FILTER (WHERE delivered_at::DATE = day)) / 60.0 AS hours
FROM deliveries
GROUP BY ALL;
