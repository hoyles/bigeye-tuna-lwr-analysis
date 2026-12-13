# ==============================================================================
# 92_cluster_trips.R
# -- targeting clusters within trips, and 5-degree cells
#
# Sections 2.2 and 4.8. Analysis dataset (one fish per set, so fish are sets).
# Trips by their most common cluster, trips whose sets fall in more than one
# cluster, sets outside their trip's most common cluster, runs of consecutive sets
# outside it, and switches between consecutive sets against random order within
# trips (200 permutations).
# ENGINE AND TIMING: no model; seconds.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
d <- readRDS(file.path(OUT, "final_dataset.rds"))$d
d <- d[order(d$tripf, d$workdate), ]
stopifnot(nrow(d) == length(unique(d$setid)))                 # one fish per set
stopifnot(all(tapply(d$Cluster, d$setid, function(x) length(unique(x))) == 1))
modal <- tapply(d$Cluster, d$tripf, function(x) names(sort(table(x), decreasing = TRUE))[1])
ties  <- sum(tapply(d$Cluster, d$tripf, function(x) { t <- table(x); sum(t == max(t)) > 1 }))
d$nonmodal <- d$Cluster != modal[as.character(d$tripf)]
ncl <- tapply(d$Cluster, d$tripf, function(x) length(unique(x)))
combos <- table(tapply(d$Cluster, d$tripf, function(x) paste(sort(unique(x)), collapse = "+")))
runs <- unlist(lapply(split(d$nonmodal, d$tripf), function(x) { r <- rle(x); r$lengths[r$values] }))
sw <- function(x) sum(x[-1] != x[-length(x)])
sp <- split(d$Cluster, d$tripf)
set.seed(20261118)
perm <- replicate(200, sum(sapply(sp, function(x) sw(sample(x)))))
tl <- read.csv(file.path(OUT, "TableR57_trip_hbf_latitude.csv"))   # 35_'s trip table
stopifnot(all(as.character(tl$cluster) == modal[as.character(tl$tripf)]))
res <- list(
  trips_by_cluster = table(modal), ties = ties,
  trip_lat_median = tapply(tl$abslat, tl$cluster, median), trip_hbf_median = tapply(tl$hbf, tl$cluster, median),
  trips_n_clusters = table(ncl), trips_multi = sum(ncl > 1), trips = length(ncl), combos = combos,
  sets = nrow(d), sets_nonmodal = sum(d$nonmodal), pct_nonmodal = 100 * mean(d$nonmodal),
  runs = length(runs), runs_single = sum(runs == 1),
  switches = sw_obs <- sum(sapply(sp, sw)), switches_random = mean(perm),
  modal_share_median = median(sapply(sp, function(x) max(table(x)) / length(x))))
str(res)
saveRDS(res, file.path(OUT, "cluster_trips.rds"))
message("92_cluster_trips.R complete")
