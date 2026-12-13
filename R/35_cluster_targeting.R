# ==============================================================================
# 35_cluster_targeting.R
# -- targeting cluster and hooks between floats
#
# Sections 4.8 and 5.6. Analysis dataset. The targeting cluster (K-means on the
# species composition of each set; section 3.6) is added to Model A to see whether
# omitting it changes the spatial, length, or variance-component results. The
# script also tabulates median latitude and HBF of trips by cluster, to check
# which cluster fishes deeper.
# ENGINE: gam; REML for reported estimates, ML for the AIC comparison.
# TIMING: four fits on 14,570 fish, serial, 30-60 min. Each fit is saved under a
# name that hashes its formula and method.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
set.seed(20260826)

dat <- readRDS(file.path(OUT, "final_dataset.rds"))
d <- dat$d
d$Clusterf <- factor(d$Cluster)
cat(sprintf("final dataset: %d fish | Cluster levels: %s\n\n",
            nrow(d), paste(levels(d$Clusterf), collapse = ", ")))

# ---------------------------------------------------------------------------
# 1. WHAT ARE THE CLUSTERS?
# ---------------------------------------------------------------------------
cat("=== 1. characterising the targeting clusters ===\n")
cl <- d %>% group_by(Clusterf) %>%
  summarise(fish = dplyr::n(), pct = 100*dplyr::n()/nrow(d),
            trips = n_distinct(tripf), lat_med = median(lat), abslat_med = median(abs(lat)),
            lon_med = median(lon), hbf_med = median(hbf, na.rm = TRUE),
            hbf_mean = mean(hbf, na.rm = TRUE), len_med = median(length),
            .groups = "drop")
print(as.data.frame(cl %>% mutate(across(where(is.numeric), ~round(.x, 2)))), row.names = FALSE)

cat("\n  latitude distribution by cluster (absolute degrees):\n")
print(round(t(sapply(split(abs(d$lat), d$Clusterf), quantile, c(.1,.25,.5,.75,.9))), 1))

# ---------------------------------------------------------------------------
# 2. HBF BY LATITUDE AND CLUSTER: which cluster fishes deeper?
# ---------------------------------------------------------------------------
cat("\n=== 2. does HBF rise or fall with distance from the tropics? ===\n")
d$latband <- cut(abs(d$lat), c(0, 5, 10, 15, 20, 45),
                 labels = c("0-5", "5-10", "10-15", "15-20", "20+"))
lb <- d %>% group_by(latband) %>%
  summarise(fish = dplyr::n(), trips = n_distinct(tripf),
            hbf_med = median(hbf, na.rm = TRUE), hbf_mean = mean(hbf, na.rm = TRUE),
            .groups = "drop")
print(as.data.frame(lb %>% mutate(across(where(is.numeric), ~round(.x, 2)))), row.names = FALSE)
# test at TRIP level, since HBF is a trip-level covariate (ICC 0.968)
tl <- d %>% group_by(tripf) %>%
  summarise(hbf = mean(hbf, na.rm = TRUE), abslat = mean(abs(lat)),
            cluster = names(sort(table(Clusterf), decreasing = TRUE))[1], .groups = "drop")
ct <- cor.test(tl$abslat, tl$hbf, method = "spearman", exact = FALSE)
cat(sprintf("\n  TRIP-level correlation of HBF with |latitude|: rho = %+.3f, p = %s (n = %d trips)\n",
            ct$estimate, format.pval(ct$p.value, digits = 3), nrow(tl)))
cat("  (tested at trip level because HBF is effectively constant within a trip)\n")
cat("\n  trip-level HBF by cluster:\n")
print(as.data.frame(tl %>% group_by(cluster) %>%
  summarise(trips = dplyr::n(), hbf_med = median(hbf), hbf_mean = round(mean(hbf), 2),
            abslat_med = round(median(abslat), 1), .groups = "drop")), row.names = FALSE)
kw <- kruskal.test(hbf ~ factor(cluster), data = tl)
cat(sprintf("  Kruskal-Wallis across clusters: chi2 = %.2f, df = %d, p = %s\n",
            kw$statistic, kw$parameter, format.pval(kw$p.value, digits = 3)))
# HBF against |latitude| need not be monotonic, in which case a rank correlation
# summarises it poorly; the medians by band show the shape.
keep <- !is.na(lb$hbf_med) & !is.na(lb$latband)   # drop the unassigned band
hm <- lb$hbf_med[keep]
hb <- as.character(lb$latband[keep])
cat(sprintf("\n  HBF median by |latitude| band: %s\n",
            paste(sprintf("%s = %g", hb, hm), collapse = "; ")))
cat(sprintf("  monotonic in |latitude|? %s\n",
            if (all(diff(hm) >= 0) || all(diff(hm) <= 0)) "yes"
            else sprintf("NO -- peaks at %s", hb[which.max(hm)])))

# ---------------------------------------------------------------------------
# 3. DOES ADDING CLUSTER CHANGE ANYTHING?
# ---------------------------------------------------------------------------
cat("\n=== 3. does omitting Cluster bias the model? ===\n")
SP <- "te(lon, lat, mon, k = c(6,6,4), bs = c('cr','cr','cc'))"
RE <- "s(obs_name, bs='re') + s(tripf, bs='re')"
# Trip random slope adopted 2026-08-31 (32_): the specification these results
# are compared against must be the one the paper uses.
f0 <- as.formula(paste("logwt ~ s(loglen, k=20) +", RE,
                       "+ s(loglen_c, tripf, bs='re') + sexf +", SP, "+ yrf"))
f1 <- update(f0, . ~ . + Clusterf)
# ENGINE BY PURPOSE, not by convenience. This script's numbers are quoted in
# section 4.8, and bam(discrete = TRUE) is an approximation reserved for
# resampling and cross-validation. Two exact fits are therefore made of each
# model: REML for everything REPORTED, since REML gives less biased variance
# components and the observer and trip SDs are among what is reported; and ML for
# the AIC comparison alone, because m0 and m1 differ in a FIXED effect and REML
# likelihoods are not comparable across those.
JOBDIR <- file.path(OUT, "cluster_jobs")
if (!dir.exists(JOBDIR)) dir.create(JOBDIR, recursive = TRUE)
fitc <- function(f, method, id) {
  fh <- substr(digest::digest(deparse(f)), 1, 8)
  outf <- file.path(JOBDIR, paste0(id, "_", fh, "_", method, ".rds"))
  if (file.exists(outf)) { cat(sprintf("  (cached) %s %s", id, method), "
"); return(readRDS(outf)) }
  t0 <- Sys.time()
  m <- gam(f, data = d, family = scat, method = method, gamma = 1.4)
  cat(sprintf("  fitted %s %s in %.1f min", id, method,
              as.numeric(difftime(Sys.time(), t0, units = "mins"))), "
")
  saveRDS(m, outf); m
}
m0 <- fitc(f0, "REML", "m0"); m1 <- fitc(f1, "REML", "m1")
m0ML <- fitc(f0, "ML", "m0");  m1ML <- fitc(f1, "ML", "m1")
cat(sprintf("  without Cluster: AIC %.1f | with Cluster: AIC %.1f | dAIC %+.1f\n",
            AIC(m0ML), AIC(m1ML), AIC(m1ML) - AIC(m0ML)))
cf <- coef(m1)[grep("^Clusterf", names(coef(m1)))]
se <- summary(m1)$se[grep("^Clusterf", names(summary(m1)$se))]
cat("\n  Cluster coefficients (vs cluster 1):\n")
for (i in seq_along(cf))
  cat(sprintf("    %-12s %+.4f +/- %.4f = %+.2f%% (95%% CI %+.2f to %+.2f%%)\n",
      names(cf)[i], cf[i], se[i], 100*(exp(cf[i])-1),
      100*(exp(cf[i]-1.96*se[i])-1), 100*(exp(cf[i]+1.96*se[i])-1)))

gete <- function(mm, p) { lab <- sapply(mm$smooth, function(z) z$label)
  i <- grep(p, lab, fixed = TRUE); if (!length(i)) return(NA_real_)
  sum(mm$edf[mm$smooth[[i[1]]]$first.para:mm$smooth[[i[1]]]$last.para]) }
gesd <- function(mm, p) { lab <- sapply(mm$smooth, function(z) z$label)
  i <- grep(p, lab, fixed = TRUE); if (!length(i)) return(NA_real_)
  sd(coef(mm)[mm$smooth[[i[1]]]$first.para:mm$smooth[[i[1]]]$last.para]) }
# Saved, not only printed. These four pairs went to the console alone, so the
# manuscript's "spatial edf 24.92 -> 24.58, observer SD 4.81% -> 4.80%" could not
# be checked against anything, and RESULTS_FOR_MANUSCRIPT carried a different pair
# from a superseded fit with no way to tell which was current.
moved <- data.frame(
  term    = c("spatial edf", "length edf", "observer SD %", "trip SD %"),
  without = c(gete(m0, "te("), gete(m0, "s(loglen)"),
              100*(exp(gesd(m0, "s(obs_name)"))-1), 100*(exp(gesd(m0, "s(tripf)"))-1)),
  with    = c(gete(m1, "te("), gete(m1, "s(loglen)"),
              100*(exp(gesd(m1, "s(obs_name)"))-1), 100*(exp(gesd(m1, "s(tripf)"))-1)))
cat("\n  do the other terms move?\n")
cat(sprintf("    spatial edf : %.2f -> %.2f\n", gete(m0,"te("), gete(m1,"te(")))
cat(sprintf("    length edf  : %.2f -> %.2f\n", gete(m0,"s(loglen)"), gete(m1,"s(loglen)")))
cat(sprintf("    observer SD : %.2f%% -> %.2f%%\n",
            100*(exp(gesd(m0,"s(obs_name)"))-1), 100*(exp(gesd(m1,"s(obs_name)"))-1)))
cat(sprintf("    trip SD     : %.2f%% -> %.2f%%\n",
            100*(exp(gesd(m0,"s(tripf)"))-1), 100*(exp(gesd(m1,"s(tripf)"))-1)))

LENS <- c(90, 100, 120, 140, 160)
pred <- function(mm, withC) {
  nd <- data.frame(loglen = log(LENS), loglen_c = log(LENS) - mean(d$loglen),
                   lat = median(d$lat), lon = median(d$lon), mon = 6,
                   sexf = factor("F", levels = levels(d$sexf)),
                   yrf = factor(levels(d$yrf)[5], levels = levels(d$yrf)),
                   obs_name = factor(levels(d$obs_name)[1], levels = levels(d$obs_name)),
                   tripf = factor(levels(d$tripf)[1], levels = levels(d$tripf)))
  if (withC) nd$Clusterf <- factor(levels(d$Clusterf)[1], levels = levels(d$Clusterf))
  exp(as.numeric(predict(mm, nd, exclude = c("s(obs_name)","s(tripf)","s(loglen_c,tripf)"))))
}
p0 <- pred(m0, FALSE); p1 <- pred(m1, TRUE)
cat("\n  predicted weight (kg), observer and trip effects excluded:\n")
print(data.frame(length_cm = LENS, without = round(p0,4), with = round(p1,4),
                 pct = round(100*(p1-p0)/p0, 3)), row.names = FALSE)
cat(sprintf("\n  max |change| in predicted weight from adding Cluster: %.3f%%\n",
            max(abs(100*(p1-p0)/p0))))

write_csv(moved, file.path(OUT, "TableR106_targeting_term_movement.csv"))
write_csv(cl, file.path(OUT, "TableR56_cluster_summary.csv"))
write_csv(tl, file.path(OUT, "TableR57_trip_hbf_latitude.csv"))
saveRDS(list(cl = cl, tl = tl, aic = c(no = AIC(m0ML), yes = AIC(m1ML)), cf = cf, se = se,
             moved = moved, engine = "gam: REML reported, ML for the AIC comparison"),
        file.path(OUT, "cluster_targeting.rds"))
message("35_cluster_targeting.R complete")
