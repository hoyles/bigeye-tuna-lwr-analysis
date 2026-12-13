# ==============================================================================
# 66_fine_scale_correlation.R
# -- residual correlation between sets of the same trip
#
# Supplementary Text S1.2. Analysis dataset, residuals from Model A. Correlation
# between pairs of sets in the same trip, by distance and by days apart, before
# and after removing the trip mean, with the number of pairs in every bin. Also
# compares the spatial surfaces of Model A at gamma = 1 and 1.4 to see where they
# differ.
# ENGINE: pairwise sums on about 450,000 pairs, then two bam(discrete = TRUE) fits.
# TIMING: 2-4 min.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
set.seed(20260903)
CELL <- 5; MIN_SETS <- 10; REF_LEN <- 120

fm <- readRDS(file.path(OUT, "final_model.rds")); m <- fm$m
d  <- readRDS(file.path(OUT, "final_dataset.rds"))$d
d <- d %>% mutate(obs_name = factor(obs_name), tripf = factor(tripf),
                  sexf = factor(sexf), yrf = factor(yrf),
                  loglen_c = loglen - mean(loglen)) %>% as.data.frame()
d$r <- as.numeric(d$logwt - as.numeric(predict(m, newdata = d)))
d$dayn <- as.numeric(as.Date(d$workdate))
d <- d %>% group_by(tripf) %>% mutate(rc = r - mean(r)) %>% ungroup() %>% as.data.frame()
cat(sprintf("n = %d fish (one per set) in %d trips | residual SD %.4f\n",
            nrow(d), nlevels(d$tripf), sd(d$r)))

gcd <- function(lon1, lat1, lon2, lat2) {
  p <- pi/180
  6371 * acos(pmin(1, pmax(-1, sin(lat1*p)*sin(lat2*p) +
                             cos(lat1*p)*cos(lat2*p)*cos((lon2-lon1)*p))))
}

# ------------------------------------------------------------------------------
# 1. within-trip pairs
# ------------------------------------------------------------------------------
vr <- stats::var(d$r); vc <- stats::var(d$rc)
acc <- vector("list", nlevels(d$tripf)); k <- 0
for (tp in levels(d$tripf)) {
  z <- d[d$tripf == tp, ]
  if (nrow(z) < 3) next
  ij <- t(utils::combn(nrow(z), 2))
  k <- k + 1
  acc[[k]] <- data.frame(
    dist = gcd(lon360(z$lon[ij[,1]]), z$lat[ij[,1]], lon360(z$lon[ij[,2]]), z$lat[ij[,2]]),
    lag  = abs(z$dayn[ij[,1]] - z$dayn[ij[,2]]),
    praw = (z$r[ij[,1]]  - mean(d$r))  * (z$r[ij[,2]]  - mean(d$r))  / vr,
    pcen = (z$rc[ij[,1]] - mean(d$rc)) * (z$rc[ij[,2]] - mean(d$rc)) / vc)
}
P <- bind_rows(acc[seq_len(k)])
cat(sprintf("%s within-trip pairs from %d trips\n\n", format(nrow(P), big.mark=","), k))

cat("=== correlation by DISTANCE between sets in the same trip ===\n")
brd <- c(-1, 10, 25, 50, 100, 200, 500, 1000, 1e5)
byd <- P %>% mutate(b = cut(dist, brd)) %>% group_by(b) %>%
  summarise(pairs = dplyr::n(), raw = mean(praw), centred = mean(pcen), .groups="drop")
print(as.data.frame(byd %>% mutate(across(c(raw,centred), ~round(.x,4)))), row.names=FALSE)
cat("  'raw' includes the common trip component (65_: ICC 0.017), so it is\n")
cat("  positive at every distance by construction. 'centred' has the trip mean\n")
cat("  removed: decay with distance THERE is genuine fine-scale structure.\n")

cat("\n=== correlation by DAY LAG between sets in the same trip ===\n")
brl <- c(-1, 0, 1, 3, 7, 14, 30, 1e5)
byl <- P %>% mutate(b = cut(lag, brl)) %>% group_by(b) %>%
  summarise(pairs = dplyr::n(), raw = mean(praw), centred = mean(pcen), .groups="drop")
print(as.data.frame(byl %>% mutate(across(c(raw,centred), ~round(.x,4)))), row.names=FALSE)
cat("  Distance and elapsed time are confounded within a trip; reported so the\n")
cat("  two can at least be compared, not so one can be attributed.\n")


# ------------------------------------------------------------------------------
# 1b. CROSS the two axes. Within a trip there is exactly one set per day (checked
# below), so day lag and set adjacency are the same ordering, and the marginal
# tables above cannot separate distance from time. Crossing them can: read DOWN a
# column for the effect of time at roughly fixed distance, ACROSS a row for the
# effect of distance at fixed time.
# ------------------------------------------------------------------------------
spd <- d %>% group_by(tripf, dayn) %>% summarise(s = dplyr::n(), .groups = "drop")
cat(sprintf("\n  sets per trip-day: %.1f%% of %s trip-days carry exactly one set\n",
            100*mean(spd$s == 1), format(nrow(spd), big.mark = ",")))
cat(sprintf("  pairs at lag 0 (same day): %d\n", sum(P$lag == 0)))

P$db <- cut(P$dist, c(-1, 25, 100, 300, 1e5), labels = c("<25km","25-100","100-300",">300"))
P$lb <- cut(P$lag,  c(0, 1, 3, 7, 1e5),       labels = c("1 day","2-3","4-7",">7"))
x <- P %>% filter(!is.na(db), !is.na(lb)) %>% group_by(lb, db) %>%
  summarise(n = dplyr::n(), corr = mean(pcen), .groups = "drop")
cat("\n=== correlation by distance x day lag (trip-centred) ===\n")
print(as.data.frame(tidyr::pivot_wider(x, id_cols = lb, names_from = db,
                                       values_from = corr) %>%
                    mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)
cat("=== pair counts ===\n")
print(as.data.frame(tidyr::pivot_wider(x, id_cols = lb, names_from = db,
                                       values_from = n)), row.names = FALSE)
write_csv(x, file.path(OUT, "TableR101_distance_by_lag.csv"))
cat(sprintf("\n  nearest bin vs farthest, centred: %+.4f (%s pairs) against %+.4f (%s pairs)\n",
            byd$centred[1], format(byd$pairs[1], big.mark=","),
            byd$centred[nrow(byd)], format(byd$pairs[nrow(byd)], big.mark=",")))

# ------------------------------------------------------------------------------
# 2. where do the gamma = 1 and gamma = 1.4 spatial surfaces disagree?
# ------------------------------------------------------------------------------
SP <- "te(lon, lat, mon, k = c(6,6,4), bs = c('cr','cr','cc'))"
RE <- "s(obs_name, bs='re') + s(tripf, bs='re') + s(loglen_c, tripf, bs='re')"
form <- as.formula(paste("logwt ~ s(loglen, k=20) +", RE, "+ sexf +", SP, "+ yrf"))
cat("\n=== where does the extra flexibility at gamma = 1 go? ===\n")
t0 <- Sys.time()
m1 <- bam(form, data = d, family = scat, method = "fREML", discrete = TRUE, gamma = 1.0)
m2 <- bam(form, data = d, family = scat, method = "fREML", discrete = TRUE, gamma = 1.4)

d$clon <- floor(lon360(d$lon)/CELL)*CELL + CELL/2
d$clat <- floor(d$lat/CELL)*CELL + CELL/2
dens <- d %>% group_by(clon, clat) %>%
  summarise(sets = n_distinct(setf), .groups="drop") %>% filter(sets >= MIN_SETS)
nd <- dens %>% select(clon, clat) %>% tidyr::crossing(mon = 1:12) %>%
  mutate(lon = clon, lat = clat, loglen = log(REF_LEN),
         loglen_c = log(REF_LEN) - mean(d$loglen),
         sexf = factor("F", levels = levels(d$sexf)),
         yrf  = factor(levels(d$yrf)[5], levels = levels(d$yrf)),
         obs_name = factor(levels(d$obs_name)[1], levels = levels(d$obs_name)),
         tripf    = factor(levels(d$tripf)[1],    levels = levels(d$tripf))) %>%
  as.data.frame()
EX <- c("s(obs_name)", "s(tripf)", "s(loglen_c,tripf)")
nd$f1 <- as.numeric(predict(m1, nd, exclude = EX))
nd$f2 <- as.numeric(predict(m2, nd, exclude = EX))
cellw <- nd %>% group_by(clon, clat) %>%
  summarise(d1 = mean(f1), d2 = mean(f2), .groups="drop") %>%
  mutate(d1 = d1 - mean(d1), d2 = d2 - mean(d2),
         absdiff = 100*abs(exp(d1 - d2) - 1)) %>%
  left_join(dens, by = c("clon","clat"))

sl <- stats::cor.test(log(cellw$sets), cellw$absdiff, method = "spearman")
cat(sprintf("  %d masked cells | mean |difference| between surfaces %.2f%%\n",
            nrow(cellw), mean(cellw$absdiff)))
cat(sprintf("  Spearman(log sets, |difference|) = %+.3f, p = %.3f\n",
            as.numeric(sl$estimate), sl$p.value))
q <- cellw %>% mutate(tert = dplyr::ntile(sets, 3)) %>% group_by(tert) %>%
  summarise(cells = dplyr::n(), median_sets = median(sets),
            mean_absdiff = mean(absdiff), .groups = "drop")
print(as.data.frame(q %>% mutate(mean_absdiff = round(mean_absdiff,3))), row.names=FALSE)
cat("  A NEGATIVE correlation means the two surfaces disagree most where data are\n")
cat("  thinnest, which is the signature of over-fitting at gamma = 1. A flat or\n")
cat("  positive relationship means gamma is suppressing structure where there ARE\n")
cat("  data, which would be an argument against gamma rather than for it.\n")
cat(sprintf("  spatial edf: gamma=1.0 %.1f | gamma=1.4 %.1f | fits took %.1f min\n",
            sum(m1$edf[m1$smooth[[which(vapply(m1$smooth,function(z)z$label,"")=="te(lon,mon,lat)")]]$first.para:
                       m1$smooth[[which(vapply(m1$smooth,function(z)z$label,"")=="te(lon,mon,lat)")]]$last.para]),
            sum(m2$edf[m2$smooth[[which(vapply(m2$smooth,function(z)z$label,"")=="te(lon,mon,lat)")]]$first.para:
                       m2$smooth[[which(vapply(m2$smooth,function(z)z$label,"")=="te(lon,mon,lat)")]]$last.para]),
            as.numeric(difftime(Sys.time(), t0, units="mins"))))

write_csv(byd, file.path(OUT, "TableR99_within_trip_distance.csv"))
write_csv(cellw, file.path(OUT, "TableR100_gamma_surface_difference.csv"))
saveRDS(list(by_dist = byd, by_lag = byl, cells = cellw,
             spearman = c(rho = as.numeric(sl$estimate), p = sl$p.value)),
        file.path(OUT, "fine_scale_correlation.rds"))
message("66_fine_scale_correlation.R complete")
