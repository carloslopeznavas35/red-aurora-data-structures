PRAGMA foreign_keys = ON;

CREATE TABLE locations (
  location_id TEXT PRIMARY KEY,
  name TEXT NOT NULL,
  type TEXT NOT NULL,
  x_km REAL NOT NULL,
  y_km REAL NOT NULL,
  capacity INTEGER NOT NULL CHECK (capacity >= 0)
);

CREATE TABLE connections (
  source TEXT NOT NULL REFERENCES locations(location_id),
  target TEXT NOT NULL REFERENCES locations(location_id),
  distance_km REAL NOT NULL CHECK (distance_km >= 0),
  travel_time_min REAL NOT NULL CHECK (travel_time_min >= 0),
  risk REAL NOT NULL CHECK (risk BETWEEN 0 AND 1),
  capacity INTEGER NOT NULL CHECK (capacity >= 0),
  PRIMARY KEY (source, target)
);

CREATE TABLE events (
  event_id TEXT PRIMARY KEY,
  time_min REAL NOT NULL,
  origin TEXT NOT NULL REFERENCES locations(location_id),
  destination TEXT NOT NULL REFERENCES locations(location_id),
  priority INTEGER NOT NULL CHECK (priority >= 1),
  load REAL NOT NULL CHECK (load >= 0),
  event_type TEXT NOT NULL,
  status TEXT NOT NULL
);

CREATE TABLE measurements (
  measurement_id TEXT PRIMARY KEY,
  time_min REAL NOT NULL,
  location_id TEXT NOT NULL REFERENCES locations(location_id),
  variable TEXT NOT NULL,
  value REAL,
  unit TEXT NOT NULL,
  quality TEXT NOT NULL
);
