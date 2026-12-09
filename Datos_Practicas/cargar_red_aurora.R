load_red_aurora_csv <- function(base_dir = ".") {
  list(
    locations = read.csv(file.path(base_dir, "locations.csv"), stringsAsFactors = FALSE),
    connections = read.csv(file.path(base_dir, "connections.csv"), stringsAsFactors = FALSE),
    events = read.csv(file.path(base_dir, "events.csv"), stringsAsFactors = FALSE),
    measurements = read.csv(file.path(base_dir, "measurements.csv"), stringsAsFactors = FALSE)
  )
}

load_red_aurora_sqlite <- function(db_path = "red_aurora.sqlite") {
  if (!requireNamespace("DBI", quietly = TRUE) ||
      !requireNamespace("RSQLite", quietly = TRUE)) {
    stop("Install DBI and RSQLite to use the SQLite loader")
  }

  con <- DBI::dbConnect(RSQLite::SQLite(), db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  list(
    locations = DBI::dbReadTable(con, "locations"),
    connections = DBI::dbReadTable(con, "connections"),
    events = DBI::dbReadTable(con, "events"),
    measurements = DBI::dbReadTable(con, "measurements")
  )
}
