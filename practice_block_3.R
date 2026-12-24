# =============================================================
## =============================================================
# Data Structures and Algorithms -- Block 3 (Weeks 11, 13 and 14)
# Data on Disk | Greedy and Divide and Conquer | Dynamic Programming
#
# Completed from course-provided starter code. Parts marked
# "(provided)" were supplied ready-made by the course.
# =============================================================

# ---- SETUP (run first, before any week) ----
# The data folder is looked up relative to the working directory.
candidate_dirs <- c("Datos_Practicas", "../Datos_Practicas")
base_dir <- candidate_dirs[dir.exists(candidate_dirs)][1]
if (is.na(base_dir)) stop("Datos_Practicas was not found. Set base_dir to its path.")
source(file.path(base_dir, "cargar_red_aurora.R"))
aurora <- load_red_aurora_csv(base_dir)


# =============================================================
# WEEK 11 -- Data on Disk
# =============================================================
library(readr); library(DBI); library(RSQLite); library(terra)
output_dir <- tempdir()      # files of this week go here, never in Datos_Practicas/

# Public elevation map of Madrid (Terrain Tiles, AWS Open Data, about 230 KB).
# It is downloaded from the internet unless a copy named madrid_dem.tif
# exists in Datos_Practicas/.
dem_path <- file.path(output_dir, "madrid_dem.tif")
local_copy <- file.path(base_dir, "madrid_dem.tif")
if (file.exists(local_copy)) file.copy(local_copy, dem_path, overwrite = TRUE)
if (!file.exists(dem_path))
  download.file("https://s3.amazonaws.com/elevation-tiles-prod/geotiff/8/125/96.tif",
                dem_path, mode = "wb")
elev <- project(rast(dem_path), "EPSG:25830")  # to metres (UTM 30N)
elev

# Red Aurora on the map: the Central Depot L01 is placed at Puerta del Sol
# (UTM 30N); x_km and y_km are kilometres from it.
x_sol <- 440290; y_sol <- 4474257
sites_x <- x_sol + 1000 * aurora$locations$x_km
sites_y <- y_sol + 1000 * aurora$locations$y_km


# EXERCISE 1 -- One map, three formats: text, binary and GeoTIFF
v <- round(as.numeric(values(elev)[, 1]), 1)
v_csv <- v; v_csv[is.na(v_csv)] <- -9999       # the text file uses -9999 for "no data"
csv_path <- file.path(output_dir, "elev.csv"); write_csv(data.frame(elevation = v_csv), csv_path)
bin_path <- file.path(output_dir, "elev.bin")
con <- file(bin_path, "wb"); writeBin(v, con, size = 8); close(con)
tif_path <- file.path(output_dir, "elev.tif"); writeRaster(elev, tif_path, overwrite = TRUE)

# File sizes in KB, side by side
round(c(
  CSV = file.size(csv_path) / 1024,
  Binary = file.size(bin_path) / 1024,
  GeoTIFF = file.size(tif_path) / 1024
), 2)

# Reading times: CSV and binary
system.time(read_csv(csv_path, show_col_types = FALSE))[["elapsed"]]
system.time({ con <- file(bin_path, "rb"); readBin(con, "double", n = length(v)); close(con) })[["elapsed"]]

# Read the CSV back, treating -9999 as missing and elevation as a number
read_back <- read_csv(csv_path, na = "-9999", col_types = cols(elevation = col_double()), show_col_types = FALSE)

sum(is.na(read_back$elevation))
mean(read_back$elevation, na.rm = TRUE)

# Jump directly to the Central Depot cell in the binary file (8 bytes per value)
cell <- cellFromXY(elev, cbind(x_sol, y_sol)) # number of the cell of the Central Depot
con <- file(bin_path, "rb")
seek(con, where = (cell - 1) * 8, origin = "start")
z <- readBin(con, "double", n = 1, size = 8)
close(con)
c(z, round(extract(elev, cbind(x_sol, y_sol))[1, 1], 1))   # check: both values should match

plot(elev, main = "Madrid: elevation (m) and Red Aurora")
points(sites_x, sites_y, pch = 19)
text(sites_x, sites_y, aurora$locations$location_id, pos = 3, cex = 0.7)


# EXERCISE 2 -- Resolution and cost: a coarser map
# Cells 4 times wider, each one the mean of the original cells
elev_x4 <- aggregate(elev, fact = 4, fun = "mean", na.rm = TRUE)

# Number of cells and maximum elevation: original vs. coarser map
c(ncell(elev), ncell(elev_x4))

c(max(values(elev), na.rm = TRUE), max(values(elev_x4), na.rm = TRUE))
par(mfrow = c(1, 2))
plot(elev, main = "original"); plot(elev_x4, main = "cells 4 times wider")
par(mfrow = c(1, 1))


# EXERCISE 3 -- SQLite: parameterised query and index
db_path <- file.path(output_dir, "red_aurora_copia.sqlite")
file.copy(file.path(base_dir, "red_aurora.sqlite"), db_path, overwrite = TRUE)
con <- dbConnect(SQLite(), db_path)
latest_query <- "SELECT measurement_id, time_min, value FROM measurements
           WHERE location_id = ? AND quality = 'ok' ORDER BY time_min DESC LIMIT 1"
# Latest reliable reading of L03
dbGetQuery(con, latest_query, params = list("L03"))

# The same query on 300,000 rows and 1,000 locations, first without an index.
set.seed(11)
large <- aurora$measurements[rep(1:15, times = 20000), ]
large$location_id <- sprintf("L%04d", sample(1:1000, nrow(large), TRUE))
dbWriteTable(con, "large", large, overwrite = TRUE)
large_query <- "SELECT measurement_id, time_min, value FROM large
             WHERE location_id = ? AND quality = 'ok' ORDER BY time_min DESC LIMIT 1"
ids <- sprintf("L%04d", 1:100)
system.time(for (id in ids) dbGetQuery(con, large_query, params = list(id)))[["elapsed"]]
# Index on the columns the query filters and sorts by
dbExecute(con, "CREATE INDEX idx_large_location_quality_time ON large(location_id, quality, time_min DESC)")

# Time the same 100 queries again, now with the index
system.time(for (id in ids) dbGetQuery(con, large_query, params = list(id)))[["elapsed"]]
dbDisconnect(con)


# =============================================================
# WEEK 13 -- Greedy and Divide and Conquer
# =============================================================

# EXERCISE 1 -- Activity selection: one crew, many tasks
# Each pending event occupies the single response crew from time_min
# until time_min + 3 * load (minutes).
tasks_13 <- data.frame(event_id = aurora$events$event_id,
                       start = aurora$events$time_min,
                       finish = aurora$events$time_min + 3 * aurora$events$load)

# Greedy selection: visit tasks in the order given by `rule` (earliest finish
# by default) and keep each one that does not overlap those already chosen
select_activities <- function(start, finish, rule = finish) {
  chosen <- integer(0); last_finish <- -Inf
  for (i in order(rule)) {
    compatible = start[i] >= last_finish
    if (compatible) {chosen <- c(chosen, i); last_finish <- finish[i]}
  }
  chosen
}
sel_finish_13 <- select_activities(tasks_13$start, tasks_13$finish)
tasks_13$event_id[sel_finish_13]
sel_start_13 <- select_activities(tasks_13$start, tasks_13$finish, rule = tasks_13$start)
tasks_13$event_id[sel_start_13]

# Brute-force check (provided): try every group of k tasks, from the largest k down.
brute_force_max <- function(start, finish) {
  for (k in length(start):1) for (idx in combn(length(start), k, simplify = FALSE)) {
    o <- idx[order(start[idx])]
    if (all(start[o][-1] >= finish[o][-k])) return(k)   # no overlaps: k is the maximum
  }
}
brute_force_max(tasks_13$start, tasks_13$finish)

# Plot (provided): the tasks on a time line; the chosen ones in orange.
draw_tasks <- function(chosen, title) {
  n <- nrow(tasks_13)
  plot(NA, xlim = c(0, 75), ylim = c(0.5, n + 0.5), xlab = "time (min)", ylab = "",
       yaxt = "n", main = title)
  axis(2, at = 1:n, labels = tasks_13$event_id, las = 1, cex.axis = 0.7)
  segments(tasks_13$start, 1:n, tasks_13$finish, 1:n, lwd = 6,
           col = ifelse(1:n %in% chosen, "darkorange", "grey80"))
}
par(mfrow = c(1, 2))
draw_tasks(sel_finish_13, "Earliest finish"); draw_tasks(sel_start_13, "Earliest start")
par(mfrow = c(1, 1))

# EXERCISE 2 -- Coin change: when greedy works and when it fails
# Greedy rule: always take the largest coin that fits
greedy_coins <- function(amount, coins) {
  used <- c()
  for (m in sort(coins, decreasing = TRUE)) {
    while (amount >= m) { used <- c(used, m); amount <- amount - m }
  }
  used
}
greedy_coins(341, c(200, 100, 50, 20, 10, 5, 2, 1))
greedy_coins(6, c(1, 3, 4))

# Exhaustive minimum (provided), fine for small amounts.
exhaustive_min <- function(amount, coins) {
  if (amount == 0) return(0)
  min(sapply(coins[coins <= amount], function(m) 1 + exhaustive_min(amount - m, coins)))
}
greedy_n <- sapply(1:15, function(x) length(greedy_coins(x, c(1, 3, 4))))
optimal_n <- sapply(1:15, exhaustive_min, coins = c(1, 3, 4))
which(greedy_n > optimal_n)                     # amounts where greedy uses more coins

# EXERCISE 3 -- Merge sort: divide, conquer, combine
# Merges two sorted vectors (provided)
merge_sorted <- function(a, b) {
  result <- numeric(length(a) + length(b)); i <- 1; j <- 1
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
  if (length(x) <= 1) return(x)            # base case
  mid <- length(x) %/% 2
  left <- merge_sort(x[1:mid])             # sort the first half
  right <- merge_sort(x[(mid+1):length(x)])    # sort the second half
  merge_sorted(left,right)                 # merge the two sorted halves
}
merge_sort(c(8, 3, 7, 1, 9, 4))
temperatures_13 <- aurora$measurements$value[aurora$measurements$quality == "ok"]
merge_sort(temperatures_13)
identical(merge_sort(temperatures_13), sort(temperatures_13))


# =============================================================
# WEEK 14 -- Dynamic Programming
# =============================================================

# EXERCISE 1 -- Fibonacci: repeated subproblems, memo and table
# fib(20) by naive recursion, memoisation and a table
calls <- 0
fib_naive <- function(n) {
  calls <<- calls + 1
  if (n <= 1) return(n)
  fib_naive(n - 1) + fib_naive(n - 2)
}
memo <- new.env(hash = TRUE)               # the cache: a hash table
fib_memo <- function(n) {
  calls <<- calls + 1
  key <- as.character(n)
  # if fib(n) was already solved, return the stored value
  if (!is.null(memo[[key]])) {return(memo[[key]])}
  memo[[key]] <- if (n <= 1) n else fib_memo(n - 1) + fib_memo(n - 2)
  memo[[key]]
}
fib_table <- function(n) {
  table <- c(0, 1)                         # table[k + 1] holds fib(k)
  if (n >= 2) for (k in 2:n) {
    table[k + 1] <- table[k] + table[k - 1]
  }
  table[n + 1]
}
calls <- 0; fib_naive(20); calls
calls <- 0; fib_memo(20); calls
fib_table(20)

# Plot (provided): calls of both versions for n = 1, ..., 20 (log scale).
naive_n <- sapply(1:20, function(n) { calls <<- 0; fib_naive(n); calls })
memo_n <- sapply(1:20, function(n) { memo <<- new.env(hash = TRUE); calls <<- 0; fib_memo(n); calls })
plot(1:20, naive_n, log = "y", type = "b", pch = 19, xlab = "n", ylab = "calls (log scale)")
lines(1:20, memo_n, type = "b", pch = 19, col = "darkorange")
legend("topleft", c("naive recursion", "with memo"), col = c("black", "darkorange"), pch = 19)


# EXERCISE 2 -- Coin change by DP (bottom-up)
# best[x + 1] is the minimum number of coins for amount x.
dp_coins <- function(amount, coins) {
  best <- c(0, rep(Inf, amount))
  for (x in 1:amount) for (m in coins[coins <= x]) {
    # try m as the last coin and keep the best option
    best[x+1] = min(best[x+1], best[x-m+1]+1)
  }
  best[amount + 1]
}
dp_coins(6, c(1, 3, 4))
greedy_coins <- function(amount, coins) {   # (provided): the greedy rule of week 13
  used <- c()
  for (m in sort(coins, decreasing = TRUE))
    while (amount >= m) { used <- c(used, m); amount <- amount - m }
  used
}
dp_n <- as.numeric(sapply(1:30, dp_coins, coins = c(1, 6, 3)))
greedy_n <- as.numeric(sapply(1:30, function(x) length(greedy_coins(x, c(1, 6, 3)))))
which(greedy_n > dp_n)                         # amounts where greedy uses more coins


# EXERCISE 3 -- 0/1 knapsack: which events can a crew of 5 take on?
# Each event needs `load` crew members and is worth 6 - priority
# (priority 1 -> 5 points). Each event is taken whole or not at all.
weight <- aurora$events$load
value <- 6 - aurora$events$priority
knapsack_dp <- function(weight, value, W) {
  T <- matrix(0, length(weight) + 1, W + 1)      # T[i + 1, c + 1]: first i items, capacity c
  for (i in seq_along(weight)) for (c in 0:W) {
    T[i + 1, c + 1] <- T[i, c + 1]                               # skip item i
    # if item i fits, keep the better of skipping it and taking it
    if(weight[i] <= c){T[i + 1, c + 1] <- max(T[i + 1, c + 1], T[i, c-weight[i] + 1] + value[i])}
  }
  T
}
T_14 <- knapsack_dp(weight, value, 5)
T_14[13, 6]

reconstruct <- function(T, weight, W) {          # (provided): walk the table backwards
  chosen <- integer(0); c <- W
  for (i in length(weight):1) if (T[i + 1, c + 1] != T[i, c + 1]) {   # the value changed: taken
    chosen <- c(i, chosen); c <- c - weight[i]
  }
  chosen
}
aurora$events$event_id[reconstruct(T_14, weight, 5)]

# Greedy by value per crew member (provided), for comparison.
ordering <- order(-value / weight, weight); used <- 0; greedy <- integer(0)
for (i in ordering) if (used + weight[i] <= 5) { greedy <- c(greedy, i); used <- used + weight[i] }
aurora$events$event_id[greedy]; sum(value[greedy])
print(aurora$events$event_id[greedy_items])
greedy_value <- sum(values_14[greedy_items])
print(greedy_value)
cat("Greedy value:", greedy_value, "| optimal value:", optimal_value, "\n")
stopifnot(greedy_value <= optimal_value)   # greedy can never beat the DP optimum
