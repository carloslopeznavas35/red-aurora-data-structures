# =============================================================
# Block 2 -- Prioritize Events and Traverse a Network (Weeks 5-10)
#
# Binary search trees, priority queues, data validation and graph
# algorithms (BFS, DFS, Dijkstra) on the Red Aurora dataset
# (events.csv, locations.csv, connections.csv; the CSV files are
# never modified).
#
# Course-supplied material: the exercise structure and the loader
# script cargar_red_aurora.R (function load_red_aurora_csv), whose
# names are kept exactly as supplied.
#
# Run this script from the repository root: the data lives in
# ./Datos_Practicas
# =============================================================

library(igraph)
library(collections)

base_dir <- "Datos_Practicas"
source(file.path(base_dir, "cargar_red_aurora.R"))   # supplied by the course
aurora <- load_red_aurora_csv(base_dir)

# Baseline: sort the whole table. Week 6 replaces this with a heap.
event_key <- with(aurora$events, order(priority, time_min, event_id))
print(aurora$events[event_key, c("event_id", "priority", "time_min")])


# =============================================================
# WEEK 5 -- Recursion and Hierarchy
# =============================================================

## Tasks:
##  - Insert the time_min of events E001-E006 IN ARRIVAL ORDER into a
##    BST and describe the resulting shape.
##  - Insert the SAME six values in a different (shuffled) order and
##    compare the shape of the tree.
##  - Implement recursive search with an explicit base case and trace
##    the call stack for at least two values.
##  - Explain why arrival order matters for a BST used as a scheduler.

new_node <- function(value) list(value = value, left = NULL, right = NULL)

# Recursive insertion. Smaller values go to the left subtree, larger
# values to the right one; the (possibly new) subtree is assigned back
# into node$left / node$right. A value that is already in the tree is
# ignored, so repeated time_min values would be stored only once.
bst_insert <- function(node, value) {
  stopifnot(is.numeric(value), length(value) == 1, !is.na(value))
  if (is.null(node)) return(new_node(value))
  if (value < node$value) {
    node$left <- bst_insert(node$left, value)
  } else if (value > node$value) {
    node$right <- bst_insert(node$right, value)
  }
  node
}

# Recursive search. Base case: reaching NULL means the value is not in
# the tree. Each call prints the node it visits, indented by depth, so
# the call stack can be traced.
bst_search <- function(node, value, depth = 0) {
  stopifnot(is.numeric(value), length(value) == 1, !is.na(value))
  prefix <- paste(rep("  ", depth), collapse = "")
  if (is.null(node)) {
    cat(prefix, "NULL -> not found (base case)\n")
    return(FALSE)
  }

  cat(prefix, "[depth ", depth, "] visiting node ", node$value, "\n", sep = "")
  if (value == node$value) {
    cat(prefix, "found ", node$value, " at depth ", depth, "\n", sep = "")
    return(TRUE)
  }
  child_node <- if (value < node$value) node$left else node$right
  bst_search(child_node, value, depth + 1)
}

arrival_times  <- c(5, 8, 12, 14, 20, 22)   # Task 1: arrival order
shuffled_times <- c(14, 8, 20, 5, 12, 22)   # Task 2: shuffled order

arrival_tree  <- Reduce(bst_insert, arrival_times, NULL)
shuffled_tree <- Reduce(bst_insert, shuffled_times, NULL)

# Task 3: trace the search in the shuffled tree.
# Searching 12 visits 14 -> 8 -> 12 and finds it at depth 2.
# Searching 10 visits 14 -> 8 -> 12 and then reaches NULL (not found).
print(bst_search(shuffled_tree, 12))
print(bst_search(shuffled_tree, 10))

# --- Short answer: compare the shape and height of your two trees. Why
#     does events.csv being already sorted by time_min matter for a BST
#     used as a scheduler? ---
# In arrival order every new value is larger than all previous ones, so
# it always goes to the right: the tree degenerates into a chain (a
# linked list) of six levels (height 5), and searching costs O(n). The
# shuffled order gives a tree with three levels (height 2): root 14,
# children 8 and 20, leaves 5, 12 and 22. For shuffled insertion orders
# the expected height is O(log n), so the expected search cost is
# O(log n). This is not guaranteed, because a plain BST does not
# rebalance itself.

## Extra (optional) -- Inorder traversal
## Task: implement bst_inorder(node), run it on both trees and compare.

# Inorder traversal: left subtree, then the node, then right subtree.
bst_inorder <- function(node) {
  if (is.null(node)) return(c())
  c(bst_inorder(node$left), node$value, bst_inorder(node$right))
}

print(bst_inorder(arrival_tree))
print(bst_inorder(shuffled_tree))

# --- Do both trees produce the same sequence? Why, despite having very
#     different shapes? Is bst_inorder() actually sorting the values? ---
# Yes, both trees give the same ascending sequence. Every value in a left
# subtree is smaller than its node and every value in a right subtree is
# larger, so visiting left-node-right always yields ascending order,
# whatever the shape. bst_inorder() does not sort anything itself: the
# ordering was established by the comparisons made during insertion, and
# the traversal only reads it out in O(n).


# =============================================================
# WEEK 6 -- Priority
# =============================================================

## collections::priority_queue() pops the element with the HIGHEST
## numeric priority first. In Red Aurora the priority column means the
## opposite (1 is the most urgent, see metadata.json), and the required
## order is the three-field tie-break (priority, time_min, event_id), not
## a single number. The solution is to encode the three fields into ONE
## composite key that preserves lexicographic order, then negate it, so
## that the smallest (priority, time_min, event_id) tuple is popped first.
##
## Tasks:
##  a) insert the 12 events into a priority queue.
##  b) use the key (priority, time_min, event_id) so that ties are
##     resolved deterministically.
##  c) extract the events in attention order.
##  d) compare against sorting the whole table after every insertion.
##  e) solve a variant with two events sharing the SAME priority AND the
##     same time_min (event_id "E101" and "E102", both priority = 2,
##     time_min = 22).

# Composite key: priority dominates, then time_min, then the numeric part
# of event_id. Each field gets a decimal "slot" wide enough for the
# largest value present, so a field can never overflow into the one above
# it (for example, an id such as E101 must not spill into time_min).
# The same call must be used for every event that goes into one queue.
make_composite_key <- function(priority, time_min, event_id) {
  event_num <- suppressWarnings(as.integer(substring(event_id, 2)))
  stopifnot(!anyNA(event_num), !anyNA(priority), !anyNA(time_min),
            all(priority >= 0), all(time_min >= 0), all(event_num >= 0),
            all(time_min == round(time_min)))
  id_slot   <- 10^ceiling(log10(max(event_num) + 1))
  time_slot <- 10^ceiling(log10(max(time_min) + 1))
  priority * time_slot * id_slot + time_min * id_slot + event_num
}

# Pushes every event with its negated key (smallest key = highest
# priority for collections) and pops them all, returning the event ids in
# attention order.
attention_order_from_queue <- function(events) {
  keys <- make_composite_key(events$priority, events$time_min, events$event_id)
  pq <- priority_queue()
  for (i in seq_len(nrow(events))) {
    pq$push(events$event_id[i], priority = -keys[i])
  }
  order_out <- character(0)
  while (pq$size() > 0) {
    order_out <- c(order_out, pq$pop())
  }
  order_out
}

# a) + b) + c) Build the queue from the 12 real events and extract them.
events <- aurora$events
attention_order <- attention_order_from_queue(events)

# d) Verify against ordering the full table by (priority, time_min,
# event_id). The two orders must be identical.
expected_order <- events$event_id[
  order(events$priority, events$time_min, events$event_id)
]
print(identical(attention_order, expected_order))   # should be TRUE
# Note: this string comparison of event_id matches the numeric part only
# while all ids have the same number of digits (E001, E002, ...). The
# composite key uses the numeric part, so it also works for ids without
# zero-padding, where a plain string sort would not.

# e) Tie variant: push the 12 real events PLUS two new events with the
# SAME priority AND the same time_min as E006 (priority = 2,
# time_min = 22), and check where they land relative to E006.
new_events <- data.frame(
  event_id = c("E101", "E102"),
  time_min = c(22, 22),
  priority = c(2, 2),
  stringsAsFactors = FALSE
)
all_events <- rbind(
  events[, c("event_id", "time_min", "priority")],
  new_events
)

tie_order <- attention_order_from_queue(all_events)
print(tie_order)
stopifnot(identical(
  tie_order,
  all_events$event_id[order(all_events$priority, all_events$time_min,
                            all_events$event_id)]
))

# Where do the new events land relative to E006? Since the three events
# share priority and time_min, event_id decides: E006, then E101, then
# E102.
tie_positions <- match(c("E006", "E101", "E102"), tie_order)
names(tie_positions) <- c("E006", "E101", "E102")
print(tie_positions)

# --- Short answer: why is a single priority number not enough here, and
#     what does encoding (priority, time_min, event_id) into one
#     composite number actually buy you? ---
# A single priority number cannot order events that share the same
# priority. The composite key encodes the whole tuple in one number
# whose numeric order equals the lexicographic order of the tuple, so
# the queue gives a deterministic order: urgency first, then arrival
# time, and finally the event identifier, which is unique and therefore
# resolves every remaining tie.

# --- What would happen to the cost of extracting events in order if,
#     instead of a priority queue, you re-sorted the full events table
#     after every insertion? ---
# Each re-sort costs O(n log n), and it is repeated for every one of the
# n insertions, giving O(n^2 log n) in total. With a heap-based priority
# queue each push and each pop costs O(log n), so inserting and
# extracting all n events costs O(n log n) in total.

## In-class exercise -- Unseen ID padding
# The composite key takes the numeric part of event_id with
# as.integer(substring(event_id, 2)). Because the slot widths are derived
# from the largest id present, ids that do not follow the E0xx
# zero-padding convention (for example "E7" or "E1000") are still ordered
# by their numeric value without overflowing into the time_min field.
# An id whose suffix is not a number produces NA, which
# make_composite_key() rejects with an error instead of ordering it
# silently in the wrong place.


# =============================================================
# WEEK 7 -- Integrate and Debug
# =============================================================

## Tasks:
##  1. Use events.csv and locations.csv together (already loaded above).
##  2. Inject one synthetic event whose origin is "L99" (a location that
##     does not exist in locations.csv) and detect it BEFORE it is pushed
##     into the priority queue.
##  3. Simulate a malformed priority value (text instead of an integer)
##     and detect it instead of letting it fail silently.
##  4. Document one decision corrected since Week 5.

valid_location_ids <- aurora$locations$location_id
stopifnot("origin" %in% colnames(events))

# Synthetic event: a copy of the first real event with a new id and an
# origin that does not exist.
bad_origin_event <- events[1, ]
bad_origin_event$event_id <- "E900"
bad_origin_event$origin <- "L99"
events_with_bad <- rbind(events, bad_origin_event)

# Check every origin/destination (whichever of these columns exist)
# against the real location ids, and report the failing events.
location_columns <- intersect(c("origin", "destination"), colnames(events_with_bad))
invalid_reference <- rep(FALSE, nrow(events_with_bad))
for (column in location_columns) {
  invalid_reference <- invalid_reference |
    !(events_with_bad[[column]] %in% valid_location_ids)
}
cat("Events with an invalid location reference:",
    events_with_bad$event_id[invalid_reference], "\n")

# Only validated events may be pushed into the priority queue.
valid_events <- events_with_bad[!invalid_reference, ]
stopifnot(!("E900" %in% valid_events$event_id))

# Malformed priority: put the text "high" in one row, coerce the column
# with as.integer() and detect the NA this produces (and any priority
# below 1, since 1 is the most urgent value).
malformed_events <- events
malformed_events$priority <- as.character(malformed_events$priority)
malformed_events$priority[2] <- "high"
priority_int <- suppressWarnings(as.integer(malformed_events$priority))
invalid_priority <- is.na(priority_int) | priority_int < 1
cat("Events with an invalid priority:",
    malformed_events$event_id[invalid_priority], "\n")

## Extra (optional) -- Detect a duplicate event_id
## Task: verify that the 12 real events have unique ids, then simulate an
## accidental duplicate (a re-sent copy of E001 with a different load)
## and show that the check catches it before it reaches the queue.
print(any(duplicated(events$event_id)))   # FALSE: the real ids are unique

duplicate_event <- events[events$event_id == "E001", ]
if ("load" %in% colnames(duplicate_event) && is.numeric(duplicate_event$load)) {
  duplicate_event$load <- duplicate_event$load + 1
}
events_with_duplicate <- rbind(events, duplicate_event)

duplicated_ids <- unique(
  events_with_duplicate$event_id[duplicated(events_with_duplicate$event_id)]
)
cat("Duplicated event ids:", duplicated_ids, "\n")

# --- Short answer: what decision from Week 5 are you correcting in Week
#     6/7, and what evidence from the real events.csv data justified the
#     change? ---
# In Week 5 the BST used time_min as the only scheduling key. Week 6
# showed that urgency comes first: attention order is (priority,
# time_min, event_id), and time_min and event_id only break ties. The
# evidence is the comparison below between the arrival order in
# events.csv (sorted by time_min) and the attention order: every position
# where they differ is an event that a time-only BST would have served in
# the wrong order.
print(identical(events$event_id, expected_order))
print(which(events$event_id != expected_order))


# =============================================================
# WEEK 8 -- Build the Graph
# =============================================================

## Exercise 1 -- Build the Red Aurora graph
## Task: build it from the two CSVs only -- no node or edge written by
## hand -- as both representations, and confirm the result is clean.

# Single boundary for building the graph: the rest of the script depends
# only on build_graph(locations, connections).
# locations.csv has a column literally called "name" (the human-readable
# label, e.g. "Central Depot"); igraph would mistake it for the vertex
# key and swallow location_id completely. So "name" is renamed to
# "location_name" and location_id becomes "name", which lets the graph
# be indexed by "L01".
build_graph <- function(locations, connections) {
  stopifnot(all("location_id" %in% colnames(locations)),
            all(c("source", "target", "travel_time_min") %in% colnames(connections)))

  # Every source/target in connections.csv must be a real location_id.
  valid_ids <- locations$location_id
  invalid_edges <- connections[!(connections$source %in% valid_ids) |
                                 !(connections$target %in% valid_ids), ]
  stopifnot(nrow(invalid_edges) == 0)

  # Dijkstra requires finite, strictly positive travel times.
  stopifnot(!anyNA(connections$travel_time_min),
            all(connections$travel_time_min > 0))

  vertices <- locations
  colnames(vertices)[colnames(vertices) == "name"] <- "location_name"
  colnames(vertices)[colnames(vertices) == "location_id"] <- "name"
  # igraph takes the vertex name from the first column of the vertices table.
  vertices <- vertices[, c("name", setdiff(colnames(vertices), "name"))]

  # igraph takes the endpoints from the first two columns of the edge table.
  edges <- connections[, c("source", "target",
                           setdiff(colnames(connections), c("source", "target")))]

  graph_from_data_frame(edges, directed = FALSE, vertices = vertices)
}

aurora_graph <- build_graph(aurora$locations, aurora$connections)

adj_list   <- as_adj_list(aurora_graph)
# sparse = FALSE gives a regular matrix; sparse = TRUE stores only the
# non-zero entries, which saves the storage used by all the zeros.
adj_matrix <- as_adjacency_matrix(aurora_graph, sparse = FALSE)
print(dim(adj_matrix))   # 10 x 10, as expected
print(sum(adj_matrix))   # 34, as expected (each edge is counted twice)
stopifnot(sum(adj_matrix) == 2 * ecount(aurora_graph))

# The weights are already edge attributes, taken from the CSV's own
# columns; nothing has to be added by hand.
print(E(aurora_graph)$travel_time_min)

# A weighted adjacency matrix uses 0 for "no edge", so a real edge with
# weight 0 would be indistinguishable from a missing one. That is why
# travel times must be strictly positive (checked in build_graph) and why
# the non-edges are then marked explicitly as NA.
weight_matrix <- as_adjacency_matrix(aurora_graph, attr = "travel_time_min",
                                     sparse = FALSE)
print(weight_matrix["L01", ])
non_edge_cells <- which(adj_matrix == 0)
weight_matrix[non_edge_cells] <- NA

# Plot the network using the real coordinates (x_km, y_km) as the layout.
stopifnot(all(c("x_km", "y_km") %in% vertex_attr_names(aurora_graph)))
plot(aurora_graph,
     layout = cbind(V(aurora_graph)$x_km, V(aurora_graph)$y_km),
     vertex.label = V(aurora_graph)$name,
     edge.label = E(aurora_graph)$travel_time_min,
     main = "Red Aurora network",
     sub = "Edge labels: travel time (min)")

## Exercise 2 -- Build an adjacency list by hand (no igraph)
## Task: before trusting as_adj_list(), build one yourself. These are
## fictional connections, not Red Aurora data.
from_nodes <- c("A", "A", "B")
to_nodes   <- c("B", "C", "C")
manual_list <- list()
for (node in unique(c(from_nodes, to_nodes))) {
  manual_list[[node]] <- character(0)
}
for (i in seq_along(from_nodes)) {
  u <- from_nodes[i]
  v <- to_nodes[i]
  # Add v to u's entry AND u to v's entry: both directions, because the
  # graph is undirected.
  manual_list[[u]] <- c(manual_list[[u]], v)
  manual_list[[v]] <- c(manual_list[[v]], u)
}
print(manual_list)

# --- Why does every edge need to be added to TWO entries, not one? Is
#     that a decision igraph makes for you, or is it something else? ---
# An undirected edge u--v means that v is a neighbour of u AND u is a
# neighbour of v. An adjacency list answers "who are the neighbours of
# x?" by reading x's own entry, so the edge must appear in both entries,
# otherwise traversing from v would never reach u. This follows from the
# graph being undirected, not from an igraph choice; as_adj_list() simply
# does it for us. A directed graph would store each edge only once.

## Exercise 3 -- Query cost: matrix vs. list
## Task: using the real graph, is there a direct connection between L01
## and L06? Answer it two ways.
# Via the matrix: direct lookup of the L01-L06 cell.
print(adj_matrix["L01", "L06"] != 0)
# Via the list: check whether "L06" is among L01's neighbours.
print("L06" %in% as_ids(adj_list[["L01"]]))

# --- Both should answer TRUE -- but not at the same cost. Which one is
#     O(1) regardless of graph size? Which one is O(degree of the node)?
#     Why does this stay invisible on Red Aurora but matter on a much
#     bigger network? ---
# The matrix lookup is O(1): it indexes one cell directly. The list
# lookup is O(degree of L01), because it may have to scan the whole
# neighbour vector. With 10 locations and a handful of neighbours per
# node the difference is unmeasurable, but on a large sparse network the
# matrix needs V^2 cells of memory while the list stores only about 2E
# entries, which is what makes the list the practical choice there.

## Exercise 4 -- Degree, density, and data quality
## Task: compute each node's degree both ways, the density of the
## network, and three checks that the edge validation in Exercise 1 does
## not cover: duplicate edges, self-loops and invalid travel times.
degree_list   <- sapply(adj_list, length)
degree_matrix <- rowSums(adj_matrix)
for (node in names(degree_list)) {
  stopifnot(degree_list[[node]] == degree_matrix[[node]])
}

highest_degree_node <- names(which.max(degree_list))
print(highest_degree_node)

n_nodes <- nrow(aurora$locations)
n_edges <- nrow(aurora$connections)
# Density of an undirected graph: E / (V*(V-1)/2) = 2E / (V*(V-1)).
density_value <- n_edges / (n_nodes * (n_nodes - 1) / 2)
print(density_value)

# Data quality that the foreign key of the schema does not guarantee.
# Duplicate source-target pairs, ignoring which end is listed as "source"
# (pmin()/pmax() put each pair in a canonical order).
pairs <- paste(pmin(aurora$connections$source, aurora$connections$target),
               pmax(aurora$connections$source, aurora$connections$target),
               sep = "|")
n_duplicate_edges <- sum(duplicated(pairs))
stopifnot(n_duplicate_edges == 0)

# Self-loops: rows where source == target.
n_self_loops <- sum(aurora$connections$source == aurora$connections$target)
stopifnot(n_self_loops == 0)

# Invalid travel times: missing or not strictly positive.
n_invalid_travel <- sum(is.na(aurora$connections$travel_time_min) |
                          aurora$connections$travel_time_min <= 0)
stopifnot(n_invalid_travel == 0)

# --- The density is around 0.38. Is there a universal threshold that
#     makes a network "sparse" or "dense"? Given the degree of the
#     busiest node and this density, would you still choose the list over
#     the matrix for Red Aurora? Defend your answer. ---
# There is no universal threshold: it depends on the application.
# Density goes from 0 to 1, and a value below 0.5 can reasonably be
# called sparse. At about 0.38, roughly 62% of the possible connections
# are absent, so most cells of the matrix are zeros. For ten locations
# either structure is cheap, and the matrix gives O(1) edge lookups, but
# I would still choose the list: BFS, DFS and Dijkstra need the
# neighbours of a node, which the list returns directly in O(degree)
# while the matrix needs a scan of V cells, and the list keeps working if
# the network grows.

## Extra (optional) -- Delete an edge and observe
## Task: delete the L01--L06 connection, rebuild both representations and
## check exactly what changes.
edge_id_16 <- get.edge.ids(aurora_graph, c("L01", "L06"))
stopifnot(edge_id_16 > 0)
modified_graph <- delete_edges(aurora_graph, edge_id_16)

modified_list   <- as_adj_list(modified_graph)
modified_matrix <- as_adjacency_matrix(modified_graph, sparse = FALSE)

# Which neighbour disappeared from L01's entry?
print(setdiff(as_ids(adj_list[["L01"]]), as_ids(modified_list[["L01"]])))
# Both matrix cells must now be 0.
print(modified_matrix["L01", "L06"])
print(modified_matrix["L06", "L01"])
# Change in the degree of L01, and number of edges left in the network.
print(degree(aurora_graph)["L01"] - degree(modified_graph)["L01"])
print(ecount(modified_graph))


# =============================================================
# WEEK 9 -- Traverse and Route
# =============================================================
# igraph is used to run BFS, DFS and Dijkstra.

stopifnot(inherits(aurora_graph, "igraph"),
          all(sprintf("L%02d", 1:10) %in% V(aurora_graph)$name))

origin_9 <- "L01"
destination_9 <- "L07"
weights_9 <- E(aurora_graph)$travel_time_min
# Dijkstra is only valid with non-negative weights.
stopifnot(!anyNA(weights_9), all(weights_9 > 0))
names_9 <- V(aurora_graph)$name

# EXERCISE 1 -- BFS: discovery order and hop distances
# BFS explores the graph level by level. $dist follows the vertex order
# of the graph, NOT the discovery order, and counts hops (number of
# edges), not minutes.
bfs_result_9 <- bfs(aurora_graph, root = origin_9, dist = TRUE)
bfs_order_9 <- as_ids(bfs_result_9$order)
hops_9 <- setNames(as.integer(bfs_result_9$dist), names_9)
print(bfs_order_9)
print(hops_9)
# Nodes grouped by number of hops from L01.
print(split(names(hops_9), hops_9))

# EXERCISE 2 -- DFS: compare discovery orders
# DFS follows one branch as deep as possible before backtracking. Its
# order depends on the order in which neighbours are explored, and its
# position in the order says nothing about distance.
dfs_result_9 <- dfs(aurora_graph, root = origin_9)
dfs_order_9 <- as_ids(dfs_result_9$order)
# Table: node, BFS position, DFS position, BFS hops.
comparison_9 <- data.frame(
  node = names_9,
  bfs_position = match(names_9, bfs_order_9),
  dfs_position = match(names_9, dfs_order_9),
  bfs_hops = unname(hops_9[names_9])
)
print(comparison_9)

# EXERCISE 3 -- Dijkstra: fastest route L01 to L07
# output = "both" gives $vpath (vertices) and $epath (edges). The total
# cost is the sum of the weights of the edges on the route, and it must
# match distances(). The route minimises total travel time, so it can
# have more hops than the BFS shortest path.
dijkstra_result_9 <- shortest_paths(
  aurora_graph, from = origin_9, to = destination_9,
  weights = weights_9, algorithm = "dijkstra", output = "both"
)
route_9 <- as_ids(dijkstra_result_9$vpath[[1]])
route_edge_ids_9 <- as.integer(dijkstra_result_9$epath[[1]])
cost_9 <- sum(weights_9[route_edge_ids_9])
distance_9 <- distances(aurora_graph, v = origin_9, to = destination_9,
                        weights = weights_9, algorithm = "dijkstra")
stopifnot(isTRUE(all.equal(cost_9, as.numeric(distance_9))))

cat("Route:", paste(route_9, collapse = " -> "), "\n")
cat("Total travel time:", cost_9, "min\n")

# EXERCISE 4 -- Remove L01--L06, then compare BFS distances
# The original graph is left unchanged; the work is done on a copy.
edge_id_9 <- get.edge.ids(aurora_graph, c("L01", "L06"))
stopifnot(edge_id_9 > 0)
modified_graph_9 <- delete_edges(aurora_graph, edge_id_9)
modified_hops_9 <- setNames(
  as.integer(bfs(modified_graph_9, root = origin_9, dist = TRUE)$dist),
  names_9
)
hops_comparison_9 <- data.frame(
  node = names_9,
  before = unname(hops_9[names_9]),
  after = unname(modified_hops_9[names_9])
)
hops_comparison_9$changed <- with(hops_comparison_9, before != after)
print(hops_comparison_9)

# EXERCISE 5 -- Negative weight: hypothetical test
# Set only the L06--L09 edge to -15 and try shortest-distance queries,
# capturing the errors so the script keeps running. In an UNDIRECTED
# graph a negative edge creates a negative cycle (going back and forth
# along it lowers the total every time), so shortest paths are not
# defined. Dijkstra also needs non-negative weights, because it assumes a
# node's distance can no longer improve once the node is finalised.
negative_weights_9 <- weights_9
negative_edge_id_9 <- get.edge.ids(aurora_graph, c("L06", "L09"))
stopifnot(negative_edge_id_9 > 0)
negative_weights_9[negative_edge_id_9] <- -15

tryCatch(
  print(distances(aurora_graph, weights = negative_weights_9)),
  error = function(e) cat("All-pairs query failed:", conditionMessage(e), "\n")
)
tryCatch(
  print(distances(aurora_graph, v = "L01", to = "L09",
                  weights = negative_weights_9, algorithm = "dijkstra")),
  error = function(e) cat("Dijkstra failed:", conditionMessage(e), "\n")
)


# =============================================================
# WEEK 10 -- Justify Efficiency
# =============================================================
# Storage, construction and query costs are measured separately, using
# the graph from Weeks 8-9.

stopifnot(inherits(aurora_graph, "igraph"), vcount(aurora_graph) == 10)

# EXERCISE 1 -- Real memory versus logical matrix entries
matrix_10 <- as_adjacency_matrix(aurora_graph, sparse = FALSE)
list_10 <- as_adj_list(aurora_graph)
bytes_matrix_10 <- as.numeric(object.size(matrix_10))
bytes_list_10 <- as.numeric(object.size(list_10))

memory_comparison_10 <- data.frame(
  structure = c("Dense matrix", "Adjacency list"),
  bytes = c(bytes_matrix_10, bytes_list_10)
)
total_cells_10 <- length(matrix_10)
nonzero_10 <- sum(matrix_10 != 0)
print(memory_comparison_10)
cat("Total matrix cells:", total_cells_10, "\n")
cat("Non-zero matrix entries:", nonzero_10, "\n")

# EXERCISE 2 -- Scaling from V = 10 to V = 3000
# Average construction time per representation on random graphs with a
# target mean degree of 4.
set.seed(42)
target_degree_10 <- 4
sizes_10 <- c(10L, 100L, 1000L, 3000L)
results_10 <- data.frame()
for (n_10 in sizes_10) {
  p_10 <- target_degree_10 / (n_10 - 1)
  g_10 <- sample_gnp(n_10, p_10, directed = FALSE)
  reps_10 <- if (n_10 <= 100) 30L else if (n_10 <= 1000) 8L else 3L
  time_matrix_10 <- system.time(replicate(reps_10,
    as_adjacency_matrix(g_10, sparse = FALSE)))[["elapsed"]] / reps_10
  time_list_10 <- system.time(replicate(reps_10,
    as_adj_list(g_10)))[["elapsed"]] / reps_10
  m_10 <- as_adjacency_matrix(g_10, sparse = FALSE)
  l_10 <- as_adj_list(g_10)
  results_10 <- rbind(results_10, data.frame(
    V = vcount(g_10), E = ecount(g_10),
    bytes_matrix = as.numeric(object.size(m_10)),
    bytes_list = as.numeric(object.size(l_10)),
    seconds_matrix = time_matrix_10,
    seconds_list = time_list_10
  ))
}
print(results_10)
# Do not allocate dense matrices beyond 3000 vertices here.

# EXERCISE 3 -- Estimate memory without allocating it
# A dense numeric matrix takes about 8 * V^2 bytes (8 bytes per cell).
big_n_10 <- 10000L
estimated_bytes_10 <- 8 * big_n_10^2
estimated_MB_10 <- estimated_bytes_10 / 1e6   # decimal MB
print(estimated_MB_10)
# This is only an estimate for a dense numeric matrix, excluding overhead.

# EXERCISE 4 -- Two queries on the SAME 3000-vertex graph
# m_10 and l_10 refer to the last graph generated in Exercise 2.
# Edge query: matrix O(1), list O(degree). Neighbour query: matrix O(V)
# (scan of one row), list O(1) here because the stored vector is simply
# returned.
ids_list_10 <- lapply(l_10, as_ids)   # conversion happens BEFORE timing
node_10 <- 1L; a_10 <- 1L; b_10 <- 2L
query_reps_10 <- 5000L

time_matrix_edge_10 <- system.time(replicate(query_reps_10,
  m_10[a_10, b_10] != 0))[["elapsed"]] / query_reps_10
time_list_edge_10 <- system.time(replicate(query_reps_10,
  b_10 %in% ids_list_10[[a_10]]))[["elapsed"]] / query_reps_10
time_matrix_neighbours_10 <- system.time(replicate(query_reps_10,
  which(m_10[node_10, ] != 0)))[["elapsed"]] / query_reps_10
time_list_neighbours_10 <- system.time(replicate(query_reps_10,
  ids_list_10[[node_10]]))[["elapsed"]] / query_reps_10

# Both queries, with timings also in milliseconds.
query_comparison_10 <- data.frame(
  query = c("edge (matrix)", "edge (list)",
            "neighbours (matrix)", "neighbours (list)"),
  seconds_per_call = c(time_matrix_edge_10, time_list_edge_10,
                       time_matrix_neighbours_10, time_list_neighbours_10),
  milliseconds_per_call = 1000 * c(time_matrix_edge_10, time_list_edge_10,
                                   time_matrix_neighbours_10,
                                   time_list_neighbours_10)
)
print(query_comparison_10)

# EXERCISE 5 -- Dijkstra as a full-graph search
# Average time of a Dijkstra query from L01 to each other location.
# Dijkstra computes distances outward from the source anyway, so the
# times are expected to be of a similar size for every destination.
query_weights_10 <- E(aurora_graph)$travel_time_min
destinations_10 <- setdiff(V(aurora_graph)$name, "L01")
dijkstra_reps_10 <- 500L
dijkstra_ms_10 <- numeric(length(destinations_10))
for (i in seq_along(destinations_10)) {
  dijkstra_ms_10[i] <- system.time(replicate(dijkstra_reps_10,
    distances(aurora_graph, "L01", destinations_10[i],
              weights = query_weights_10,
              algorithm = "dijkstra")))[["elapsed"]] / dijkstra_reps_10 * 1000
}
print(data.frame(destination = destinations_10,
                 ms_per_call = dijkstra_ms_10))