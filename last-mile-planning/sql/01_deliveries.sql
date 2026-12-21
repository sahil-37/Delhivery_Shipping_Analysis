-- One clean row per delivered package. Source times carry no year; all data is from 2022.
CREATE OR REPLACE TABLE deliveries AS
SELECT
    order_id, city, region_id, courier_id, aoi_id,
    lng, lat,
    strptime('2022' || lpad(ds::VARCHAR, 4, '0'), '%Y%m%d')::DATE        AS day,
    strptime('2022-' || accept_time,   '%Y-%m-%d %H:%M:%S')              AS accepted_at,
    strptime('2022-' || delivery_time, '%Y-%m-%d %H:%M:%S')              AS delivered_at
FROM read_parquet('{raw}/*.parquet');
