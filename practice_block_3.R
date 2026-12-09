# =============================================================
# Block 3 -- Data on Disk | Greedy and Divide and Conquer |
# Dynamic Programming (Weeks 11, 13 and 14)
#
# File formats and rasters, SQLite queries and indexes, greedy
# algorithms, merge sort, and dynamic programming (Fibonacci, coin
# change, 0/1 knapsack) on the Red Aurora dataset.
#
# Course-supplied material: the exercise structure, the loader script
# cargar_red_aurora.R (function load_red_aurora_csv, names kept as
# supplied) and the functions marked "(given)".
#
# Run this script from the repository root: the data lives in
# ./Datos_Practicas
# =============================================================

library(readr)
library(DBI)
library(RSQLite)
library(terra)

# ---- SETUP ----
base_dir <- "Datos_Practicas"
source(file.path(base_dir, "cargar_red_aurora.R"))   # supplied by the course
aurora <- load_red_aurora_csv(base_dir)


# =============================================================
# WEEK 11 -- Data on Disk
# =============================================================
output_dir <- tempdir()   # files of this week go here, never in Datos_Practicas/

# Public elevation map of Madrid (Terrain Tiles, AWS Open Data, about
# 230 KB). The map is looked for in this order:
#   1. a copy named madrid_dem.tif in Datos_Practicas/;
#   2. a download, only if download_dem is TRUE.
# If neither works, the raster exercises (1 and 2) are skipped with a
# message and the rest of the script still runs.
download_dem <- TRUE

dem_path <- file.path(output_dir, "madrid_dem.tif")
local_dem_copy <- file.path(base_dir, "madrid_dem.tif")
if (file.exists(local_dem_copy)) {
  file.copy(local_dem_copy, dem_path, overwrite = TRUE)
}
if (!file.exists(dem_path) && download_dem) {
  tryCatch(
    download.file("https://s3.amazonaws.com/elevation-tiles-prod/geotiff/8/125/96.tif",
                  dem_path, mode = "wb", quiet = TRUE),
    error = function(e) {
      message("Elevation map could not be downloaded: ", conditionMessage(e))
      unlink(dem_path)   # remove a possible partial file
    },
    warning = function(w) {
      message("Elevation map could not be downloaded: ", conditionMessage(w))
      unlink(dem_path)
    }
  )
}
dem_available <- file.exists(dem_path)

if (!dem_available) {
  message("No elevation map available: put madrid_dem.tif in ", base_dir,
          " or enable download_dem. Skipping Exercises 1 and 2 of Week 11.")
} else {
  elev <- project(rast(dem_path), "EPSG:25830")   # to metres (UTM 30N), as in the slides
  print(elev)

  # Red Aurora on the map: the Central Depot L01 is placed at Puerta del
  # Sol (UTM 30N); x_km and y_km are kilometres from it.
  depot_x <- 440290
  depot_y <- 4474257
  site_x <- depot_x + 1000 * aurora$locations$x_km
  site_y <- depot_y + 1000 * aurora$locations$y_km

  # EXERCISE 1 -- One map, three formats: text, binary and GeoTIFF
  # Task: save the elevation map as CSV, as raw binary and as GeoTIFF;
  #   compare sizes and reading times, read the CSV back with its NA code,
  #   and jump to the cell of the Central Depot in the binary file.
  v <- round(as.numeric(values(elev)[, 1]), 1)
  v_csv <- v
  v_csv[is.na(v_csv)] <- -9999        # the text file uses -9999 for "no data"

  csv_path <- file.path(output_dir, "elev.csv")
  write_csv(data.frame(elevation = v_csv), csv_path)

  bin_path <- file.path(output_dir, "elev.bin")
  bin_con <- file(bin_path, "wb")
  writeBin(v, bin_con, size = 8)      # 8 bytes per cell (double)
  close(bin_con)

  tif_path <- file.path(output_dir, "elev.tif")
  writeRaster(elev, tif_path, overwrite = TRUE)

  # Size in KB and reading time of the three files, side by side.
  read_csv_seconds <- system.time(
    read_csv(csv_path, show_col_types = FALSE))[["elapsed"]]
  read_bin_seconds <- system.time({
    bin_con <- file(bin_path, "rb")
    readBin(bin_con, "double", n = length(v))
    close(bin_con)
  })[["elapsed"]]
  read_tif_seconds <- system.time(values(rast(tif_path)))[["elapsed"]]
  print(data.frame(
    format = c("CSV", "Binary", "GeoTIFF"),
    size_KB = round(file.size(c(csv_path, bin_path, tif_path)) / 1024, 1),
    read_seconds = c(read_csv_seconds, read_bin_seconds, read_tif_seconds)
  ))

  # Read the CSV back: -9999 must be read as missing, and elevation as a number.
  csv_data <- read_csv(csv_path, na = "-9999",
                       col_types = cols(elevation = col_double()))
  print(sum(is.na(csv_data$elevation)))
  print(mean(csv_data$elevation, na.rm = TRUE))

  # Jump straight to the cell of the Central Depot in the binary file.
  # Cells are numbered row by row from the top-left corner, as in the
  # file, and each one takes 8 bytes, so cell number k starts at byte
  # (k - 1) * 8.
  depot_cell <- cellFromXY(elev, cbind(depot_x, depot_y))
  stopifnot(!is.na(depot_cell))
  bin_con <- file(bin_path, "rb")
  seek(bin_con, where = (depot_cell - 1) * 8, origin = "start")
  z <- readBin(bin_con, "double", n = 1, size = 8)
  close(bin_con)
  depot_elevation <- round(extract(elev, cbind(depot_x, depot_y))[1, 1], 1)
  print(c(z, depot_elevation))        # both numbers must be equal
  stopifnot(isTRUE(all.equal(z, depot_elevation)))

  plot(elev, main = "Madrid: elevation (m) and Red Aurora")
  points(site_x, site_y, pch = 19)
  text(site_x, site_y, aurora$locations$location_id, pos = 3, cex = 0.7)

  # EXERCISE 2 -- Resolution and cost: a coarser map (short demonstration)
  # Task: build the map with cells 4 times wider, compare the number of
  #   cells and the maximum elevation, and look at both maps side by side.
  # Each coarse cell is the mean of the old cells it covers, so peaks are
  # smoothed and the maximum can only go down.
  elev_x4 <- aggregate(elev, fact = 4, fun = "mean", na.rm = TRUE)
  print(c(original = ncell(elev), x4 = ncell(elev_x4)))
  print(c(original = max(values(elev), na.rm = TRUE),
          x4 = max(values(elev_x4), na.rm = TRUE)))
  par(mfrow = c(1, 2))
  plot(elev, main = "original")
  plot(elev_x4, main = "cells 4 times wider")
  par(mfrow = c(1, 1))
}

# EXERCISE 3 -- SQLite: parameterised query and index
# Task: ask SQLite for the latest reliable reading of L03 with a
#   parameterised query; then time 100 queries on a large table without
#   and with an index.
# Working on a copy keeps the original database untouched.
source_db <- file.path(base_dir, "red_aurora.sqlite")
stopifnot(file.exists(source_db))
db_path <- file.path(output_dir, "red_aurora_copy.sqlite")
file.copy(source_db, db_path, overwrite = TRUE)
con <- dbConnect(SQLite(), db_path)

# The value is passed with "?" and params, never pasted into the SQL text.
latest_query <- "SELECT measurement_id, time_min, value FROM measurements
                 WHERE location_id = ? AND quality = 'ok' ORDER BY time_min DESC LIMIT 1"
print(dbGetQuery(con, latest_query, params = list("L03")))   # expected: M013, time 40, 20.7

# The same query on 300,000 rows and 1,000 locations, first without an index.
set.seed(11)
n_large_rows <- 300000
large <- aurora$measurements[rep(seq_len(nrow(aurora$measurements)),
                                 length.out = n_large_rows), ]
large$location_id <- sprintf("L%04d", sample(1:1000, nrow(large), TRUE))
dbWriteTable(con, "large_measurements", large, overwrite = TRUE)
large_query <- "SELECT measurement_id, time_min, value FROM large_measurements
                WHERE location_id = ? AND quality = 'ok' ORDER BY time_min DESC LIMIT 1"
query_ids <- sprintf("L%04d", 1:100)

time_queries <- function(con, sql, ids) {
  system.time(for (id in ids) dbGetQuery(con, sql, params = list(id)))[["elapsed"]]
}
seconds_without_index <- time_queries(con, large_query, query_ids)

# Index on the columns the query filters on (location_id, quality) and
# sorts by (time_min), then time the same 100 queries again.
dbExecute(con, "CREATE INDEX idx_large_location_quality_time
                ON large_measurements (location_id, quality, time_min)")
seconds_with_index <- time_queries(con, large_query, query_ids)

print(data.frame(
  index = c("without", "with"),
  seconds_for_100_queries = c(seconds_without_index, seconds_with_index)
))
dbDisconnect(con)



# =============================================================
# WEEK 13 -- Greedy and Divide and Conquer
# =============================================================

# EXERCISE 1 -- Activity selection: one crew, many tasks
# Task: choose the largest set of non-overlapping tasks with two greedy
#   rules (earliest finish, earliest start) and compare with the brute-
#   force maximum.
# Each pending event occupies the single response crew from time_min
# until time_min + 3 * load (minutes).
tasks_13 <- data.frame(event_id = aurora$events$event_id,
                       start = aurora$events$time_min,
                       finish = aurora$events$time_min + 3 * aurora$events$load)

# Visits the tasks in the order given by `rule` (by default, finish time)
# and keeps a task whenever it starts no earlier than the finish of the
# last task kept. Returns the indices of the chosen tasks.
select_activities <- function(start, finish, rule = finish) {
  stopifnot(length(start) == length(finish), all(finish >= start))
  chosen <- integer(0)
  last_finish <- -Inf
  for (i in order(rule)) {
    compatible <- start[i] >= last_finish   # can task i be added to the chosen ones?
    if (compatible) {
      chosen <- c(chosen, i)
      last_finish <- finish[i]
    }
  }
  chosen
}
sel_finish_13 <- select_activities(tasks_13$start, tasks_13$finish)
print(tasks_13$event_id[sel_finish_13])
# The same function; only the `rule` argument changes the ordering.
sel_start_13 <- select_activities(tasks_13$start, tasks_13$finish,
                                  rule = tasks_13$start)
print(tasks_13$event_id[sel_start_13])

# Check (given): try every group of k tasks, from k = 12 down.
brute_force_maximum <- function(start, finish) {
  for (k in length(start):1) for (idx in combn(length(start), k, simplify = FALSE)) {
    o <- idx[order(start[idx])]
    if (all(start[o][-1] >= finish[o][-k])) return(k)   # no overlaps: k is the maximum
  }
}
brute_force_13 <- brute_force_maximum(tasks_13$start, tasks_13$finish)
print(brute_force_13)

# Earliest finish is provably optimal for activity selection, so it must
# match the brute-force maximum. Earliest start has no such guarantee.
cat("Earliest finish chose", length(sel_finish_13), "tasks; earliest start chose",
    length(sel_start_13), "; brute-force maximum:", brute_force_13, "\n")
stopifnot(length(sel_finish_13) == brute_force_13)

# Picture (given): the tasks on a time line; the chosen ones in orange.
draw_tasks <- function(chosen, title) {
  n <- nrow(tasks_13)
  plot(NA, xlim = c(0, max(75, tasks_13$finish)), ylim = c(0.5, n + 0.5),
       xlab = "time (min)", ylab = "", yaxt = "n", main = title)
  axis(2, at = 1:n, labels = tasks_13$event_id, las = 1, cex.axis = 0.7)
  segments(tasks_13$start, 1:n, tasks_13$finish, 1:n, lwd = 6,
           col = ifelse(1:n %in% chosen, "darkorange", "grey80"))
}
par(mfrow = c(1, 2))
draw_tasks(sel_finish_13, "Earliest finish")
draw_tasks(sel_start_13, "Earliest start")
par(mfrow = c(1, 1))

# EXERCISE 2 -- Coin change: when greedy works and when it fails
# Task: give change by always taking the largest coin that fits, and find
#   the amounts where this rule uses more coins than necessary.
coins_greedy <- function(amount, coins) {
  stopifnot(amount >= 0, all(coins > 0))
  used <- c()
  for (m in sort(coins, decreasing = TRUE)) {
    while (amount >= m) {   # take coin m as many times as it fits
      used <- c(used, m)
      amount <- amount - m
    }
  }
  used
}
print(coins_greedy(341, c(200, 100, 50, 20, 10, 5, 2, 1)))
print(coins_greedy(6, c(1, 3, 4)))   # greedy gives 4 + 1 + 1, but 3 + 3 uses fewer coins

# Check (given): exhaustive minimum, fine for small amounts.
exhaustive_minimum <- function(amount, coins) {
  if (amount == 0) return(0)
  min(sapply(coins[coins <= amount],
             function(m) 1 + exhaustive_minimum(amount - m, coins)))
}
greedy_counts_13 <- sapply(1:15, function(x) length(coins_greedy(x, c(1, 3, 4))))
optimal_counts_13 <- sapply(1:15, exhaustive_minimum, coins = c(1, 3, 4))
# Amounts where greedy uses more coins than the optimum:
print(which(greedy_counts_13 > optimal_counts_13))

# EXERCISE 3 -- Merge sort: divide, conquer, combine
# Task: sort the reliable temperatures with merge sort (sort each half,
#   then merge them) and check the result against sort().
# merge_sorted() (given) merges two sorted vectors.
merge_sorted <- function(a, b) {
  result <- numeric(length(a) + length(b))
  i <- 1
  j <- 1
  for (k in seq_along(result)) {
    if (j > length(b) || (i <= length(a) && a[i] <= b[j])) {
      result[k] <- a[i]; i <- i + 1
    } else {
      result[k] <- b[j]; j <- j + 1
    }
  }
  result
}
merge_sort <- function(x) {
  stopifnot(is.numeric(x), !anyNA(x))
  if (length(x) <= 1) return(x)                  # base case
  half <- length(x) %/% 2
  left <- merge_sort(x[1:half])                  # first half
  right <- merge_sort(x[(half + 1):length(x)])   # second half
  merge_sorted(left, right)                      # combine both sorted halves
}
print(merge_sort(c(8, 3, 7, 1, 9, 4)))           # the six cards of the slides
temperatures_13 <- as.numeric(
  aurora$measurements$value[aurora$measurements$quality == "ok"]
)
sorted_temperatures_13 <- merge_sort(temperatures_13)
print(sorted_temperatures_13)
print(identical(sorted_temperatures_13, sort(temperatures_13)))   # should be TRUE



# =============================================================
# WEEK 14 -- Dynamic Programming
# =============================================================

# EXERCISE 1 -- Fibonacci: repeated subproblems, memo and table
# Task: compute fib(20) in three ways (naive recursion, memo, table) and
#   count the calls of the first two.
calls <- 0
fib_naive <- function(n) {
  calls <<- calls + 1
  if (n <= 1) return(n)
  fib_naive(n - 1) + fib_naive(n - 2)
}
memo <- new.env(hash = TRUE)               # the cache: a hash table (week 3)
fib_memo <- function(n) {
  calls <<- calls + 1
  key <- as.character(n)
  # if fib(n) was already solved, return the stored value
  if (!is.null(memo[[key]])) return(memo[[key]])
  memo[[key]] <- if (n <= 1) n else fib_memo(n - 1) + fib_memo(n - 2)
  memo[[key]]
}
fib_table <- function(n) {
  stopifnot(n >= 0, n == round(n))
  if (n <= 1) return(n)                    # also avoids the backwards sequence 2:n for n < 2
  table_dp <- c(0, 1)                      # table_dp[k + 1] holds fib(k)
  for (k in 2:n) {
    table_dp[k + 1] <- table_dp[k] + table_dp[k - 1]   # fib(k) = fib(k-1) + fib(k-2)
  }
  table_dp[n + 1]
}
calls <- 0; fib_naive_20 <- fib_naive(20); calls_naive_20 <- calls
memo <- new.env(hash = TRUE)               # start from an empty cache
calls <- 0; fib_memo_20 <- fib_memo(20); calls_memo_20 <- calls
fib_table_20 <- fib_table(20)
cat("fib(20) =", fib_naive_20, fib_memo_20, fib_table_20, "\n")
stopifnot(fib_naive_20 == fib_memo_20, fib_memo_20 == fib_table_20)
cat("Calls: naive =", calls_naive_20, "| memo =", calls_memo_20, "\n")

# Picture (given): calls of both versions for n = 1, ..., 20 (log scale).
naive_calls <- sapply(1:20, function(n) { calls <<- 0; fib_naive(n); calls })
memo_calls <- sapply(1:20, function(n) {
  memo <<- new.env(hash = TRUE); calls <<- 0; fib_memo(n); calls
})
plot(1:20, naive_calls, log = "y", type = "b", pch = 19,
     xlab = "n", ylab = "calls (log scale)")
lines(1:20, memo_calls, type = "b", pch = 19, col = "darkorange")
legend("topleft", c("naive recursion", "with memo"),
       col = c("black", "darkorange"), pch = 19)

# EXERCISE 2 -- Coin change by DP (bottom-up)
# Task: fill the table of minimum coins for every amount up to the target,
#   and find the amounts where greedy loses.
# Key idea: best[x + 1] is the minimum number of coins for amount x.
# Recurrence: if m is the LAST coin used for amount x, the rest of the
# amount (x - m) needs best[x - m + 1] coins, plus 1 for the coin m itself:
#   best[x + 1] = min over coins m <= x of (best[x - m + 1] + 1)
coins_dp <- function(amount, coins) {
  stopifnot(amount >= 0, amount == round(amount), all(coins > 0),
            all(coins == round(coins)))
  best <- c(0, rep(Inf, amount))
  for (x in seq_len(amount)) for (m in coins[coins <= x]) {
    best[x + 1] <- min(best[x + 1], best[x - m + 1] + 1)
  }
  best[amount + 1]                         # Inf if the amount cannot be formed
}
print(coins_dp(6, c(1, 3, 4)))             # 2 coins (3 + 3)
# coins_greedy() is the greedy rule of Week 13 (defined above).
dp_counts <- sapply(1:30, coins_dp, coins = c(1, 3, 4))
greedy_counts_14 <- sapply(1:30, function(x) length(coins_greedy(x, c(1, 3, 4))))
stopifnot(all(greedy_counts_14 >= dp_counts))   # no strategy can beat the optimum
# Amounts where greedy uses more coins than the optimum:
print(which(greedy_counts_14 > dp_counts))

# EXERCISE 3 -- 0/1 knapsack: which events can a crew of 5 take on?
# Task: choose the events that a crew of 5 takes on to maximise the total
#   value, recover them from the table, and compare with greedy.
# Each event needs `load` crew members and is worth 6 - priority
# (priority 1 -> 5 points). Each event is taken whole or not at all.
weights <- aurora$events$load
values_14 <- 6 - aurora$events$priority
crew_size <- 5

# table_dp[i + 1, cap + 1] is the best value using only the first i items
# with capacity cap. Recurrence for item i:
#   skip it:  table_dp[i, cap + 1]
#   take it:  table_dp[i, cap - weights[i] + 1] + values[i]   (only if it fits)
knapsack_dp <- function(weights, values, W) {
  stopifnot(length(weights) == length(values), all(weights > 0),
            all(weights == round(weights)), W >= 0, W == round(W))
  table_dp <- matrix(0, length(weights) + 1, W + 1)
  for (i in seq_along(weights)) for (cap in 0:W) {
    table_dp[i + 1, cap + 1] <- table_dp[i, cap + 1]                    # skip item i
    if (weights[i] <= cap) {                                            # item i fits
      take <- table_dp[i, cap - weights[i] + 1] + values[i]
      table_dp[i + 1, cap + 1] <- max(table_dp[i + 1, cap + 1], take)   # keep the better value
    }
  }
  table_dp
}
table_14 <- knapsack_dp(weights, values_14, crew_size)
optimal_value <- table_14[length(weights) + 1, crew_size + 1]
print(optimal_value)

reconstruct <- function(table_dp, weights, W) {   # given: walk the table backwards
  chosen <- integer(0)
  cap <- W
  for (i in length(weights):1) if (table_dp[i + 1, cap + 1] != table_dp[i, cap + 1]) {
    chosen <- c(i, chosen)                        # the value changed: item i was taken
    cap <- cap - weights[i]
  }
  chosen
}
optimal_items <- reconstruct(table_14, weights, crew_size)
print(aurora$events$event_id[optimal_items])
# The recovered items must fit in the crew and add up to the table's optimum.
stopifnot(sum(weights[optimal_items]) <= crew_size,
          sum(values_14[optimal_items]) == optimal_value)

# Greedy by value per crew member (given) -- compare.
greedy_order <- order(-values_14 / weights, weights)
used_capacity <- 0
greedy_items <- integer(0)
for (i in greedy_order) if (used_capacity + weights[i] <= crew_size) {
  greedy_items <- c(greedy_items, i)
  used_capacity <- used_capacity + weights[i]
}
print(aurora$events$event_id[greedy_items])
greedy_value <- sum(values_14[greedy_items])
print(greedy_value)
cat("Greedy value:", greedy_value, "| optimal value:", optimal_value, "\n")
stopifnot(greedy_value <= optimal_value)   # greedy can never beat the DP optimum