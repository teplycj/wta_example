-- Weekday service at each stop in each period.
-- A trip counts once per stop, even if it passes the stop twice. Riders cannot
-- board at a trip's last stop or where pickup_type is 1, and cannot get off at
-- its first stop or where drop_off_type is 1.
WITH active_trips AS (
  SELECT t.period, t.trip_id, r.route_short_name
  FROM trips AS t
  INNER JOIN active_service AS a
    ON t.period = a.period AND t.service_id = a.service_id
  INNER JOIN routes AS r
    ON t.period = r.period AND t.route_id = r.route_id
),

trip_ends AS (
  SELECT
    period,
    trip_id,
    MIN(stop_sequence) AS first_sequence,
    MAX(stop_sequence) AS last_sequence
  FROM stop_times
  GROUP BY period, trip_id
),

visits AS (
  SELECT
    s.period,
    s.stop_id,
    s.trip_id,
    a.route_short_name,
    MIN(
      CASE
        WHEN s.stop_sequence < e.last_sequence AND s.pickup_type <> 1
          THEN s.departure_min
      END
    ) AS board_min,
    MIN(
      CASE
        WHEN s.stop_sequence > e.first_sequence AND s.drop_off_type <> 1
          THEN s.arrival_min
      END
    ) AS alight_min
  FROM stop_times AS s
  INNER JOIN active_trips AS a
    ON s.period = a.period AND s.trip_id = a.trip_id
  INNER JOIN trip_ends AS e
    ON s.period = e.period AND s.trip_id = e.trip_id
  GROUP BY s.period, s.stop_id, s.trip_id, a.route_short_name
)

SELECT
  period,
  stop_id,
  COUNT(board_min) AS boarding_trips,
  COUNT(alight_min) AS alighting_trips,
  SUM(CASE WHEN board_min >= 420 AND board_min < 1140 THEN 1 ELSE 0 END) / 12.0
    AS boarding_trips_per_hour_7_to_19,
  MIN(board_min) AS first_departure_min,
  MAX(board_min) AS last_departure_min,
  (MAX(board_min) - MIN(board_min)) / 60.0 AS service_hours,
  GROUP_CONCAT(DISTINCT route_short_name) AS routes
FROM visits
GROUP BY period, stop_id
ORDER BY period, stop_id;
