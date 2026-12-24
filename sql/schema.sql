-- One set of GTFS tables for all schedule periods. GTFS IDs are only unique
-- within a feed, so every key includes the period.

CREATE TABLE period (
  period TEXT PRIMARY KEY,
  feed_file TEXT NOT NULL,
  service_date TEXT NOT NULL, -- YYYYMMDD, the ordinary weekday to measure
  weekday INTEGER NOT NULL CHECK (weekday BETWEEN 1 AND 7) -- 1 = Monday
);

CREATE TABLE routes (
  period TEXT NOT NULL REFERENCES period (period),
  route_id TEXT NOT NULL,
  route_short_name TEXT NOT NULL,
  route_long_name TEXT,
  PRIMARY KEY (period, route_id)
);

CREATE TABLE stops (
  period TEXT NOT NULL REFERENCES period (period),
  stop_id TEXT NOT NULL,
  stop_name TEXT NOT NULL,
  stop_lat REAL NOT NULL,
  stop_lon REAL NOT NULL,
  PRIMARY KEY (period, stop_id)
);

CREATE TABLE calendar (
  period TEXT NOT NULL REFERENCES period (period),
  service_id TEXT NOT NULL,
  monday INTEGER NOT NULL,
  tuesday INTEGER NOT NULL,
  wednesday INTEGER NOT NULL,
  thursday INTEGER NOT NULL,
  friday INTEGER NOT NULL,
  saturday INTEGER NOT NULL,
  sunday INTEGER NOT NULL,
  start_date TEXT NOT NULL,
  end_date TEXT NOT NULL,
  PRIMARY KEY (period, service_id)
);

CREATE TABLE calendar_dates (
  period TEXT NOT NULL REFERENCES period (period),
  service_id TEXT NOT NULL,
  date TEXT NOT NULL,
  exception_type INTEGER NOT NULL CHECK (exception_type IN (1, 2)),
  PRIMARY KEY (period, service_id, date)
);

CREATE TABLE trips (
  period TEXT NOT NULL REFERENCES period (period),
  trip_id TEXT NOT NULL,
  route_id TEXT NOT NULL,
  service_id TEXT NOT NULL,
  direction_id INTEGER,
  trip_headsign TEXT,
  PRIMARY KEY (period, trip_id),
  FOREIGN KEY (period, route_id) REFERENCES routes (period, route_id)
);

CREATE TABLE stop_times (
  period TEXT NOT NULL REFERENCES period (period),
  trip_id TEXT NOT NULL,
  stop_sequence INTEGER NOT NULL,
  stop_id TEXT NOT NULL,
  arrival_min REAL NOT NULL, -- minutes after midnight; can pass 1440
  departure_min REAL NOT NULL,
  pickup_type INTEGER NOT NULL, -- 1 = no pickup
  drop_off_type INTEGER NOT NULL, -- 1 = no drop-off
  PRIMARY KEY (period, trip_id, stop_sequence),
  FOREIGN KEY (period, trip_id) REFERENCES trips (period, trip_id),
  FOREIGN KEY (period, stop_id) REFERENCES stops (period, stop_id)
);

CREATE INDEX stop_times_stop ON stop_times (period, stop_id);

-- Services that run on each period's service date: the weekly calendar, minus
-- removed dates (exception 2), plus added dates (exception 1).
CREATE VIEW active_service AS
SELECT c.period, c.service_id
FROM calendar AS c
INNER JOIN period AS p ON c.period = p.period
WHERE
  p.service_date BETWEEN c.start_date AND c.end_date
  AND CASE p.weekday
    WHEN 1 THEN c.monday
    WHEN 2 THEN c.tuesday
    WHEN 3 THEN c.wednesday
    WHEN 4 THEN c.thursday
    WHEN 5 THEN c.friday
    WHEN 6 THEN c.saturday
    WHEN 7 THEN c.sunday
  END = 1
  AND NOT EXISTS (
    SELECT 1
    FROM calendar_dates AS d
    WHERE
      d.period = c.period
      AND d.service_id = c.service_id
      AND d.date = p.service_date
      AND d.exception_type = 2
  )
UNION
SELECT d.period, d.service_id
FROM calendar_dates AS d
INNER JOIN period AS p
  ON d.period = p.period AND d.date = p.service_date
WHERE d.exception_type = 1;
