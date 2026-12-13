# ==============================================================================
# 49_sexratio_replication.R
# -- does an observer's tendency in recording sex reproduce on separate trips?
#
# Supplementary Text S3. Retained dataset. For each observer with two or more
# trips, the trips are divided at random into two halves, the observer's effect on
# the proportion recorded as male is estimated from each half (trip effects in the
# model), and the two estimates are correlated. The null distribution reassigns
# trips to observers at random. A bootstrap over observers gives intervals for the
# observer and trip standard deviations.
# ENGINE: bam(discrete = TRUE), binomial; only correlations and comparisons are
# reported. TIMING: 500 fits on 6 workers, 5-10 min.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
library(parallel)
set.seed(20260830)

JOBDIR <- file.path(OUT, "sexrep_jobs")
if (!dir.exists(JOBDIR)) dir.create(JOBDIR, recursive = TRUE)
NPART <- 100; NPERM <- 100; NBOOT <- 300; NWORKER <- 6

DROP <- readRDS(file.path(OUT, "final_dataset.rds"))$DROP
d <- da2 %>%
  filter(processtype == "RGT", year >= 2015, year <= 2022, sex %in% c("F", "M"),
         length >= 70, length <= 200, hbf > 10, !obs_name %in% DROP) %>%
  mutate(male = as.integer(sex == "M"), loglen = log(length), lon = lon360(lon),
         obs_name = factor(obs_name), tripf = factor(tripID), yrf = factor(year)) %>%
  as.data.frame()

ob <- d %>% group_by(obs_name) %>%
  summarise(ntrip = n_distinct(tripf), nfish = dplyr::n(), .groups = "drop")
MULTI <- as.character(ob$obs_name[ob$ntrip >= 2])
cat(sprintf("all fish: %d | %d trips | %d observers | %.1f%% male\n",
            nrow(d), nlevels(d$tripf), nlevels(d$obs_name), 100*mean(d$male)))
cat(sprintf("  observers with >=2 trips: %d of %d (%.0f%% of fish), median %d trips\n",
            length(MULTI), nrow(ob), 100*sum(ob$nfish[ob$ntrip>=2])/sum(ob$nfish),
            median(ob$ntrip[ob$ntrip >= 2])))

SP   <- "te(lon, lat, mon, k = c(5,5,4), bs = c('cr','cr','cc'))"
BASE <- paste("male ~ s(loglen, k = 10) +", SP, "+ yrf")

sd_of <- function(m, lab) {
  labs <- vapply(m$smooth, function(z) z$label, character(1))
  i <- match(lab, labs); if (is.na(i)) return(NA_real_)
  sd(coef(m)[m$smooth[[i]]$first.para:m$smooth[[i]]$last.para])
}

# ------------------------------------------------------------------------------
# 1. replication across an observer's own disjoint trips
# ------------------------------------------------------------------------------
one_rep <- function(job) {
  .libPaths(LIB); suppressMessages({library(mgcv); library(dplyr)})
  set.seed(job$seed)
  dd <- D
  key <- unique(dd[, c("tripf", "obs_name")])
  key$obs_use <- as.character(key$obs_name)
  if (job$permute) {
    tab <- table(key$obs_use)
    key$obs_use <- rep(names(tab), tab)[sample(nrow(key))]
  }
  key$half <- NA_integer_
  for (o in unique(key$obs_use)) {
    idx <- which(key$obs_use == o); k <- length(idx)
    if (k < 2) { key$half[idx] <- 1L; next }
    h <- rep(1:2, length.out = k)[sample(k)]
    if (length(unique(h)) < 2) h[sample(k, 1)] <- setdiff(1:2, h[1])
    key$half[idx] <- h
  }
  key$obs_half <- paste0(key$obs_use, "__", key$half)
  dd <- dd %>% left_join(key[, c("tripf", "obs_half")], by = "tripf")
  dd$obs_half <- factor(dd$obs_half)
  m <- try(bam(male ~ s(loglen, k = 10) +
                 te(lon, lat, mon, k = c(5,5,4), bs = c('cr','cr','cc')) + yrf +
                 s(obs_half, bs = 're') + s(tripf, bs = 're'),
               data = dd, family = binomial, method = "fREML", discrete = TRUE),
           silent = TRUE)
  if (inherits(m, "try-error")) return(NULL)
  labs <- vapply(m$smooth, function(z) z$label, character(1))
  i <- match("s(obs_half)", labs)
  b <- coef(m)[m$smooth[[i]]$first.para:m$smooth[[i]]$last.para]
  names(b) <- levels(dd$obs_half)
  sp <- do.call(rbind, strsplit(names(b), "__", fixed = TRUE))
  w <- data.frame(obs = sp[,1], half = sp[,2], eff = as.numeric(b)) %>%
    filter(obs %in% MULTI2) %>%
    tidyr::pivot_wider(names_from = half, values_from = eff, names_prefix = "h")
  w <- w[stats::complete.cases(w), ]
  if (nrow(w) < 10) return(NULL)
  data.frame(permute = job$permute, rep = job$rep, n_obs = nrow(w),
             r = cor(w$h1, w$h2), rho = cor(w$h1, w$h2, method = "spearman"))
}

KEY <- script_key("49_sexratio_replication.R", nrow(d))   # cache key: this code and these data
REPF <- file.path(JOBDIR, paste0("replication_", KEY, ".rds"))
if (file.exists(REPF)) { rep_res <- readRDS(REPF); cat("  (replication cached)\n") } else {
  jobs <- c(lapply(1:NPART, function(i) list(rep = i, seed = 2000+i, permute = FALSE)),
            lapply(1:NPERM, function(i) list(rep = i, seed = 6000+i, permute = TRUE)))
  cat(sprintf("\nreplication: %d fits on %d workers ...\n", length(jobs), NWORKER))
  cl <- makeCluster(NWORKER)
  clusterExport(cl, c("D", "LIB", "MULTI2"),
                envir = list2env(list(D = d, LIB = LIB, MULTI2 = MULTI)))
  t0 <- Sys.time()
  rep_res <- bind_rows(Filter(Negate(is.null), parLapplyLB(cl, jobs, one_rep)))
  stopCluster(cl)
  cat(sprintf("  %.1f min\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  saveRDS(rep_res, REPF)
}
obs_r <- rep_res %>% filter(!permute); nul_r <- rep_res %>% filter(permute)
cat("\n=== do sex-ratio observer effects replicate across that observer's trips? ===\n")
cat(sprintf("  observers compared per split: %d (median)\n", median(obs_r$n_obs)))
cat(sprintf("  real split-half   : mean r %+.3f (sd %.3f, 95%% range %+.3f to %+.3f)\n",
            mean(obs_r$r), sd(obs_r$r), quantile(obs_r$r,.025), quantile(obs_r$r,.975)))
cat(sprintf("  permuted observers: mean r %+.3f (sd %.3f)\n", mean(nul_r$r), sd(nul_r$r)))
zr <- (mean(obs_r$r) - mean(nul_r$r)) /
      sqrt(var(obs_r$r)/nrow(obs_r) + var(nul_r$r)/nrow(nul_r))
cat(sprintf("  difference %+.3f, Z = %.2f, p = %.3g\n",
            mean(obs_r$r) - mean(nul_r$r), zr, 2*pnorm(-abs(zr))))
cat(sprintf("  fraction of real partitions above the null's 95th centile: %.2f\n",
            mean(obs_r$r > quantile(nul_r$r, .95))))
# what the fitted (gam) split predicts, for comparison -- 47_ values
SD_OBS_GAM <- 0.1823; SD_TRIP_GAM <- 0.2928
mhalf <- mean(pmax(1, ob$ntrip[ob$ntrip >= 2] / 2))
r_exp <- SD_OBS_GAM^2 / (SD_OBS_GAM^2 + SD_TRIP_GAM^2 / mhalf)
cat(sprintf("  r expected if the fitted 0.182/0.293 split were exactly true: %.2f\n", r_exp))
cat(sprintf("  (weight at length, for comparison: observed 0.62 against 0.71 expected)\n"))

# ------------------------------------------------------------------------------
# 2. cluster bootstrap over observers
# ------------------------------------------------------------------------------
one_boot <- function(job) {
  .libPaths(LIB); suppressMessages({library(mgcv); library(dplyr)})
  set.seed(job$seed)
  dd <- D
  obs <- levels(dd$obs_name); pick <- sample(obs, length(obs), replace = TRUE)
  z <- bind_rows(lapply(seq_along(pick), function(i) {
    x <- dd[dd$obs_name == pick[i], ]
    x$obs_name <- paste0(pick[i], "_", i)
    x$tripf    <- paste0(as.character(x$tripf), "_", i); x }))
  z$tripf <- factor(z$tripf); z$obs_name <- factor(z$obs_name); z$yrf <- factor(z$yrf)
  m <- try(bam(male ~ s(loglen, k = 10) +
                 te(lon, lat, mon, k = c(5,5,4), bs = c('cr','cr','cc')) + yrf +
                 s(obs_name, bs = 're') + s(tripf, bs = 're'),
               data = z, family = binomial, method = "fREML", discrete = TRUE),
           silent = TRUE)
  if (inherits(m, "try-error")) return(NULL)
  labs <- vapply(m$smooth, function(x) x$label, character(1))
  g <- function(lab) { i <- match(lab, labs)
    sd(coef(m)[m$smooth[[i]]$first.para:m$smooth[[i]]$last.para]) }
  data.frame(rep = job$rep, sd_obs = g("s(obs_name)"), sd_trip = g("s(tripf)"),
             converged = isTRUE(m$converged))
}
BOOTF <- file.path(JOBDIR, paste0("bootstrap_", KEY, ".rds"))
if (file.exists(BOOTF)) { bt <- readRDS(BOOTF); cat("  (bootstrap cached)\n") } else {
  cat(sprintf("\nbootstrap: %d refits on %d workers ...\n", NBOOT, NWORKER))
  cl <- makeCluster(NWORKER)
  clusterExport(cl, c("D", "LIB"), envir = list2env(list(D = d, LIB = LIB)))
  t0 <- Sys.time()
  bt <- bind_rows(Filter(Negate(is.null), parLapplyLB(cl,
         lapply(1:NBOOT, function(i) list(rep = i, seed = 4000+i)), one_boot)))
  stopCluster(cl)
  cat(sprintf("  %.1f min\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  saveRDS(bt, BOOTF)
}
nbad <- sum(!bt$converged | bt$sd_obs > 5 | bt$sd_trip > 5)
if (nbad) cat(sprintf("\n  %d of %d bootstrap replicates discarded (non-convergent or degenerate)\n",
                      nbad, nrow(bt)))
btu <- bt[bt$converged & bt$sd_obs <= 5 & bt$sd_trip <= 5, ]
p0 <- mean(d$male)
as_pct <- function(s) 100*(plogis(qlogis(p0)+s) - plogis(qlogis(p0)-s))/2
cat("\n=== observer-block bootstrap, logit-scale SDs (spread only; points are 47_ gam) ===\n")
cat(sprintf("  observer SD: point %.4f, bootstrap median %.4f (95%% CI %.4f-%.4f)\n",
            SD_OBS_GAM, median(btu$sd_obs), quantile(btu$sd_obs,.025), quantile(btu$sd_obs,.975)))
cat(sprintf("  trip SD    : point %.4f, bootstrap median %.4f (95%% CI %.4f-%.4f)\n",
            SD_TRIP_GAM, median(btu$sd_trip), quantile(btu$sd_trip,.025), quantile(btu$sd_trip,.975)))
cat(sprintf("  observer effect in percentage points: %.1f (95%% CI %.1f-%.1f)\n",
            as_pct(median(btu$sd_obs)), as_pct(quantile(btu$sd_obs,.025)),
            as_pct(quantile(btu$sd_obs,.975))))
rat <- btu$sd_obs / btu$sd_trip
cat(sprintf("  observer/trip ratio: median %.2f (95%% CI %.2f-%.2f); observer larger in %.0f%%\n",
            median(rat), quantile(rat,.025), quantile(rat,.975), 100*mean(rat > 1)))

# ------------------------------------------------------------------------------
cat(sprintf("\n  residual observer SD: %.1f percentage points (95%% interval %.1f to %.1f)\n",
            as_pct(median(btu$sd_obs)), as_pct(quantile(btu$sd_obs,.025)), as_pct(quantile(btu$sd_obs,.975))))

write_csv(rep_res, file.path(OUT, "TableR77_sexratio_replication.csv"))
write_csv(bt,      file.path(OUT, "TableR78_sexratio_bootstrap.csv"))
saveRDS(list(replication = rep_res, bootstrap = bt, r_expected = r_exp,
             z = zr, p0 = p0),
        file.path(OUT, "sexratio_replication.rds"))
message("49_sexratio_replication.R complete")
