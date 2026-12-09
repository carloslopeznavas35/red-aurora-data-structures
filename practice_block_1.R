# =============================================================
# Block 1 -- Organise and Query Data (Weeks 1-4)
# The exercise statements and the loader (cargar_red_aurora.R) were
# supplied by the course instructor. The implementations below are mine.
# Run from the repository root.
# =============================================================

base_dir <- "Datos_Practicas"
if (!dir.exists(base_dir)) {
  stop("Directory not found: ", base_dir,
       ". Run this script from the repository root.")
}
source(file.path(base_dir, "cargar_red_aurora.R"))
aurora <- load_red_aurora_csv(base_dir)

measurements <- aurora$measurements
events <- aurora$events
locations <- aurora$locations

stopifnot(!anyDuplicated(measurements$measurement_id))
stopifnot(all(measurements$location_id %in% locations$location_id))

# Location used for the single-location queries and the timings
target_loc <- "L07"


# =============================================================
# WEEK 1 -- Represent
# =============================================================

## Exercise 1 -- Load the Data
# Read measurements.csv into a data.frame and return it.
load_measurements <- function(path) {
  if (!file.exists(path)) {
    stop("File not found: ", path)
  }
  read.csv(path, stringsAsFactors = FALSE)
}

measurements <- load_measurements(file.path(base_dir, "measurements.csv"))
print(nrow(measurements))
print(colnames(measurements))


## Exercise 2 -- Name the Parts
# Record, field, key, variable, unit and missing value in measurements.csv.
record <- measurements[5, ]                 # one row: a data.frame with 1 row
field <- measurements$value                 # any single column (here: value); a vector
key <- measurements$measurement_id          # the column that identifies each record
variable <- measurements$variable           # what is measured
unit <- measurements$unit                   # unit of the measured value
missing_value <- measurements$quality == "missing"  # logical flag: TRUE where quality is "missing"


## Exercise 3 -- Three Representations
# Represent the first reading (M001) as a vector, as a data.frame row and
# as a list.
r1 <- measurements[1, ]

# Plain vector: every field is coerced to character, so types are lost.
vector_r1 <- as.character(unlist(r1))
# Data.frame row: keeps column names and the type of each column.
r1
# List: keeps names and the type of each field.
list_r1 <- as.list(r1)

print(vector_r1)
print(r1)
str(list_r1)


## Exercise 4 -- Three Questions
# One question answered by position, one by identifier, one by time order.

# By position: what is the value of the first reading registered?
first_registration <- measurements[1, "value"]

# By identifier: what is the value of measurement M010?
measurement_by_id <- measurements$value[which(measurements$measurement_id == "M010")]
# Extra, by a group of locations: values measured at L07 or L10
measurements_by_location <- measurements$value[which(measurements$location_id %in% c("L07", "L10"))]

# By time order: which values were registered at time_min = 30?
values_at_30min <- measurements$value[which(measurements$time_min == 30)]

print(first_registration)
print(measurement_by_id)
print(values_at_30min)


## Extra -- Represent a Location Record
# Row of locations.csv for location "L01", represented as in Exercise 3.
r_loc <- locations[locations$location_id == "L01", ]
stopifnot(nrow(r_loc) == 1)

vec_r_loc <- unlist(r_loc)
list_r_loc <- as.list(r_loc)
# Location with the largest capacity overall, and its type
largest_cap <- locations[which.max(locations$capacity), c("location_id", "type")]
print(largest_cap)

# Piece kept: load_measurements(path) and a description of the columns
# (record/field/key/variable/unit/quality).


# =============================================================
# WEEK 2 -- Preserve Order and Flow
# =============================================================

## Exercise 1 -- Ordered History
# Keep the readings ordered by time (order() is stable, so readings with
# equal time_min keep their file order).
history <- measurements[order(measurements$time_min), ]
print(head(history, 5))

# Does the file order already match time order? Check without assuming it:
# x[-length(x)] is x without its last element and x[-1] is x without its
# first one, so all() compares every element with the next one.
# TRUE means the vector is already ordered.
print(all(measurements$time_min[-length(measurements$time_min)] <= measurements$time_min[-1]))
print(all(history$time_min[-length(history$time_min)] <= history$time_min[-1]))


## Exercise 2 -- Undo Stack
# Stack of cleaning operations so the last one can be undone.
make_stack <- function() {
  items <- list()
  push <- function(x) {
    # <<- modifies 'items' in the enclosing (closure) environment.
    # list(x) keeps the element even if x is NULL.
    items[length(items) + 1] <<- list(x)
  }
  pop <- function() {
    if (length(items) == 0) return(NULL)  # empty stack
    top <- items[[length(items)]]         # the LAST element that was pushed
    items[length(items)] <<- NULL
    top
  }
  size <- function() length(items)
  list(push = push, pop = pop, size = size)
}

cleaning_stack <- make_stack()
cleaning_stack$push(list(op = "mark_suspect", measurement_id = "M008"))
cleaning_stack$push(list(op = "mark_missing", measurement_id = "M015"))
print(cleaning_stack$size())

# Undo the last operation and show what was undone and the new size
undone <- cleaning_stack$pop()
print(undone)
print(cleaning_stack$size())


## Exercise 3 -- Events as a Queue
# Process events.csv as a queue ordered by time_min.
events_queue <- events[order(events$time_min), ]
print(head(events_queue[, c("time_min", "event_id")], 3))

# Returns the first row and the queue without it.
dequeue_first <- function(queue) {
  stopifnot(is.data.frame(queue))
  if (nrow(queue) == 0) {
    return(list(item = NULL, rest = queue))  # nothing to dequeue
  }
  list(item = queue[1, ], rest = queue[-1, , drop = FALSE])
}

# Dequeue the first event; $item is the event, $rest the remaining queue
first_out <- dequeue_first(events_queue)
print(first_out$item[, c("event_id", "time_min", "event_type")])
# Dequeue again (the second event of events_queue)
second_out <- dequeue_first(first_out$rest)
print(second_out$item[, c("event_id", "time_min", "event_type")])
# The first event to leave is the one with the smallest time_min (arrival
# order), which is not necessarily the most urgent one (lowest priority number).


## Exercise 4 -- What Stays Slow?
# What information each structure keeps, and which query is still slow.
# history: keeps all measurements, sorted by time. Good for chronological
#   access, but looking up a specific measurement means scanning rows: O(n).
# cleaning_stack: keeps only the cleaning operations, in the order they were
#   done. Push/pop are O(1), but it holds no measurement data and can only
#   undo the most recent operation.
# events_queue: keeps the events sorted by time, so the next event is fast to
#   get (the first row). It has no measurement values.
# Looking up a specific measurement by ID is still O(n) with all three
# structures, since none of them is indexed by measurement_id.


## Extra -- Reorder the Queue by Priority
# Queue ordered by events$priority, ties broken by time_min.
priority_queue <- events[order(events$priority, events$time_min), ]

# Dequeue the first event of the priority queue
prior <- dequeue_first(priority_queue)
print(prior$item[, c("event_id", "time_min", "event_type", "priority")])

# Piece kept: history (ordered table), cleaning_stack, events_queue.


# =============================================================
# WEEK 3 -- Index (P1)
# =============================================================

## Exercise 1 -- Build the Index
# Build location_id -> latest reading. Readings without time_min or
# location_id cannot be placed in time or keyed, so they are skipped.
# The index keeps the latest reading as recorded, including its quality
# flag, so callers can check whether it is usable.
latest_by_location <- function(measurements) {
  stopifnot(is.data.frame(measurements),
            all(c("location_id", "time_min") %in% names(measurements)))
  valid <- !is.na(measurements$time_min) & !is.na(measurements$location_id)
  ordered <- measurements[valid, ]
  ordered <- ordered[order(ordered$time_min), ]
  latest <- new.env(hash = TRUE, parent = emptyenv())
  # Later readings overwrite earlier ones, so the last write per key wins
  for (i in seq_len(nrow(ordered))) {
    row <- ordered[i, ]
    latest[[as.character(row$location_id)]] <- row
  }
  latest
}

last_reading <- latest_by_location(measurements)
location_keys <- sort(ls(last_reading))
print(location_keys)
# Value, time_min and quality of the latest reading for each location
for (loc in location_keys) {
  reading <- last_reading[[loc]]
  cat(loc, ": value =", reading$value, ", time_min =", reading$time_min,
      ", quality =", reading$quality, "\n")
}


## Exercise 2 -- Reading Count
# Build location_id -> number of readings.
reading_count <- function(measurements) {
  stopifnot(is.data.frame(measurements), "location_id" %in% names(measurements))
  counts <- new.env(hash = TRUE, parent = emptyenv())
  for (loc in measurements$location_id) {
    key <- as.character(loc)
    if (is.null(counts[[key]])) counts[[key]] <- 0
    counts[[key]] <- counts[[key]] + 1
  }
  counts
}

rc <- reading_count(measurements)
for (loc in sort(ls(rc))) {
  cat(loc, ":", rc[[loc]], "readings\n")
}
# Test: the counts add up to the number of rows
stopifnot(sum(unlist(as.list(rc))) == nrow(measurements))


## Exercise 3 -- Duplicates and Quality
# Duplicate IDs: 0 means there are none, otherwise the position of the first one
print(anyDuplicated(measurements$measurement_id))

# Count of each quality value (NA shown if present)
print(table(measurements$quality, useNA = "ifany"))

# Rows with quality == "suspect" (which() ignores NA comparisons)
cols_shown <- c("measurement_id", "location_id", "time_min", "value")
suspect_rows <- measurements[which(measurements$quality == "suspect"), cols_shown]
print(suspect_rows)

# Rows with quality == "missing"
missing_rows <- measurements[which(measurements$quality == "missing"), cols_shown]
print(missing_rows)

# Is 'value' also NA for the rows flagged as missing?
print(table(quality = measurements$quality,
            value_is_na = is.na(measurements$value)))


## Exercise 4 -- Index vs. Linear Search
# Same question as the index, answered by scanning the history row by row.
# Ties on time_min: the index keeps the LAST such reading (last write wins),
# so the scan uses >= to return the same row.
linear_last <- function(measurements, loc) {
  stopifnot(is.data.frame(measurements), is.character(loc), length(loc) == 1)
  best <- NULL
  for (i in seq_len(nrow(measurements))) {
    row <- measurements[i, ]
    if (!is.na(row$time_min) && isTRUE(row$location_id == loc)) {
      if (is.null(best) || row$time_min >= best$time_min) best <- row
    }
  }
  best
}

lin_res <- linear_last(measurements, target_loc)
idx_res <- last_reading[[target_loc]]
print(lin_res)
print(identical(lin_res, idx_res))

# Test: both methods agree for every location in the index
for (loc in ls(last_reading)) {
  stopifnot(identical(linear_last(measurements, loc), last_reading[[loc]]))
}


## Exercise 5 -- Robustness: Unseen IDs and Duplicates
# Case-insensitive lookup that warns about unknown locations.
get_last_reading <- function(idx, location_id) {
  stopifnot(is.environment(idx), is.character(location_id), length(location_id) == 1)
  loc <- toupper(location_id)
  if (is.null(idx[[loc]])) {
    warning("location_id not found: ", location_id)
    return(NULL)
  }
  idx[[loc]]
}

# Unseen ID: warns and returns NULL instead of failing
lookup_unseen <- get_last_reading(last_reading, "L01")
print(lookup_unseen)
# Lowercase ID: converted to uppercase, so it finds the same reading
lookup_lowercase <- get_last_reading(last_reading, tolower(target_loc))
print(lookup_lowercase)

# Duplicate: inject a copy of M014 and detect it
row_m014 <- measurements[measurements$measurement_id == "M014", ]
augmented <- rbind(measurements, row_m014)
print(anyDuplicated(augmented$measurement_id))
# Test: the injected duplicate is detected
stopifnot(anyDuplicated(augmented$measurement_id) > 0)

# P1 deliverable checklist:
# [x] latest_by_location(), reading_count(), and the duplicate/quality check
# [x] reproducible tests with stopifnot()
# [ ] a short justification of the choice of structures


# =============================================================
# WEEK 4 -- Measure and Consolidate
# =============================================================

## Exercise 1 -- Grow the Dataset
# Repeat the whole table 'factor' times; each repeated row gets a distinct
# measurement_id by appending the repetition number.
grow_measurements <- function(measurements, factor) {
  stopifnot(is.data.frame(measurements), is.numeric(factor),
            length(factor) == 1, factor >= 1)
  result <- NULL
  for (j in seq_len(factor)) {
    block <- measurements
    block$measurement_id <- paste0(block$measurement_id, "_", j)
    result <- rbind(result, block)
  }
  rownames(result) <- NULL  # renumber rows so they run in order after repeating
  result
}

factors <- c(1, 10, 50, 200)
grown <- lapply(factors, function(f) grow_measurements(measurements, f))
names(grown) <- factors
print(sapply(grown, nrow))


## Exercise 2 -- Measure Linear vs. Indexed Search
# Time linear search and indexed search at each size. Each search is
# repeated n_queries times, and the totals are reported. The index is built
# once per size. The lookup time is close to the timer resolution, so it
# can show as 0.
n_queries <- 100

timing_results <- data.frame()

for (f in factors) {
  big <- grown[[as.character(f)]]

  t_linear <- system.time(
    for (k in seq_len(n_queries)) linear_last(big, target_loc)
  )[["elapsed"]]

  t_build <- system.time(
    idx <- latest_by_location(big)
  )[["elapsed"]]

  # Both methods must give the same answer before comparing their speed
  stopifnot(exists(target_loc, envir = idx, inherits = FALSE))
  stopifnot(identical(linear_last(big, target_loc), get_last_reading(idx, target_loc)))

  t_lookup <- system.time(
    for (k in seq_len(n_queries)) get_last_reading(idx, target_loc)
  )[["elapsed"]]

  timing_results <- rbind(timing_results,
    data.frame(n = nrow(big), linear_total = t_linear,
               build = t_build, lookup_total = t_lookup))
}

print(timing_results)


## Exercise 3 -- Plot Time vs. Size
# Total time of n_queries queries against the number of rows.
plot(timing_results$n, timing_results$linear_total, type = "b", col = "blue",
     ylim = range(c(timing_results$linear_total, timing_results$lookup_total)),
     xlab = "Number of rows (n)",
     ylab = paste("Time for", n_queries, "queries (seconds)"),
     main = "Linear vs Indexed Search Time")
lines(timing_results$n, timing_results$lookup_total, type = "b", col = "red")
legend("topleft", legend = c("Linear search", "Indexed search"),
       col = c("blue", "red"), lty = 1, pch = 1)


## Exercise 4 -- One Measurement Is Not Big-O
# A single measurement gives one pair (n, time), and Big-O describes how cost
# grows as n grows, so one point cannot show a growth rate. In my table, the
# linear search took 0.05 s at n = 15 and 10.92 s at n = 3000 (for 100
# queries): n grew by a factor of 200 and the time by roughly 200 as well
# (about 218x), which is the signature of O(n). The lookup stayed at about
# 0 s at every size, which is what O(1) looks like, but I could only see that
# by comparing four sizes. At small n, fixed overheads and timer resolution
# dominate, so at n = 15 both methods look almost the same and nothing
# reveals the difference. A single run is also affected by noise (other
# processes, caching), which is why I repeated each query 100 times. Finally,
# the index build time also grows with n (0.00 s to 0.10 s), so the right
# conclusion is "build once, then query almost for free", and that only
# appears across several sizes.


## Exercise 5 -- Parametrise the Path
# Block 1 with the data directory as a parameter: load with
# load_red_aurora_csv(), run sanity checks and return the three tables.
run_block1 <- function(base_dir) {
  # 1. Load using the path passed in
  tables <- load_red_aurora_csv(base_dir)

  # 2. Sanity checks
  needed <- c("locations", "events", "measurements")
  stopifnot(all(needed %in% names(tables)))

  for (nm in needed) {
    tbl <- tables[[nm]]
    stopifnot(is.data.frame(tbl), nrow(tbl) > 0)
    cat(nm, ":", nrow(tbl), "rows,", ncol(tbl), "columns\n")
    cat("  NA values:", sum(is.na(tbl)), "\n")
  }

  n_dup <- sum(duplicated(tables$measurements$measurement_id))
  cat("duplicated measurement_id:", n_dup, "\n")

  # 3. Return the three tables in a list
  list(
    locations    = tables$locations,
    events       = tables$events,
    measurements = tables$measurements
  )
}

res <- run_block1(base_dir)
print(names(res))
print(lapply(res, nrow))

# Closing: a list preserves history; a dictionary speeds up one dominant
# query. The system needs both.