# ==============================================================================
# 51_trip_slope_power.R
# -- do trips differ in the exponent, and could the difference be detected?
#
# Section 4.6.2. Analysis dataset. Model A without the trip slope is compared with
# Model A by AIC (gam ML). Datasets are then simulated with trip slopes of known
# standard deviation (fitted values from the real fit, residuals resampled from it)
# and refitted, to estimate the probability of detecting a trip slope of each size.
# Length is centred before the random slope is fitted.
# ENGINE: gam(ML), gamma = 1.4, for the observed comparison; bam(discrete = TRUE)
# for the simulation, with the observed value recomputed under bam for comparison.
# TIMING: two gam fits plus about 600 bam fits on 6 workers, 15-25 min.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
library(parallel)
set.seed(20260830)

JOBDIR <- file.path(OUT, "tripslope_jobs")
if (!dir.exists(JOBDIR)) dir.create(JOBDIR, recursive = TRUE)
NREP <- 60; NWORKER <- 6
SIGMAS <- c(0, 0.02, 0.05, 0.10, 0.20)     # SD of b across trips to simulate

d <- readRDS(file.path(OUT, "final_dataset.rds"))$d
d <- d %>% mutate(obs_name = factor(obs_name), tripf = factor(tripf),
                  sexf = factor(sexf), yrf = factor(yrf),
                  loglen_c = loglen - mean(loglen)) %>% as.data.frame()
cat(sprintf("%d fish | %d trips | %d observers | loglen centred at %.4f\n",
            nrow(d), nlevels(d$tripf), nlevels(d$obs_name), mean(d$loglen)))
lp <- d %>% group_by(tripf) %>%
  summarise(nlen = n_distinct(length), n = dplyr::n(), .groups = "drop")
cat(sprintf("distinct lengths per trip: median %d (IQR %d-%d); fish per trip median %d\n",
            median(lp$nlen), quantile(lp$nlen,.25), quantile(lp$nlen,.75), median(lp$n)))

SP <- "te(lon, lat, mon, k = c(6,6,4), bs = c('cr','cr','cc'))"
F_BASE  <- paste("logwt ~ s(loglen, k=20) + s(obs_name, bs='re') +",
                 "s(tripf, bs='re') + sexf +", SP, "+ yrf")
F_SLOPE <- paste(F_BASE, "+ s(loglen_c, tripf, bs='re')")

sd_of <- function(m, lab) {
  labs <- vapply(m$smooth, function(z) z$label, character(1))
  i <- match(lab, labs); if (is.na(i)) return(NA_real_)
  sd(coef(m)[m$smooth[[i]]$first.para:m$smooth[[i]]$last.para])
}
edf_of <- function(m, lab) {
  labs <- vapply(m$smooth, function(z) z$label, character(1))
  i <- match(lab, labs); if (is.na(i)) return(NA_real_)
  sum(m$edf[m$smooth[[i]]$first.para:m$smooth[[i]]$last.para])
}

# ------------------------------------------------------------------------------
# 1. the observed fit, under gam(ML) for quoting and bam for the power comparison
# ------------------------------------------------------------------------------
KEY <- script_key("51_trip_slope_power.R", nrow(d))   # cache key: this code and these data
run_gam <- function(nm, form) {
  f <- file.path(JOBDIR, paste0("gam_", nm, "_", KEY, ".rds"))
  if (file.exists(f)) { cat(sprintf("  gam %s: cached\n", nm)); return(readRDS(f)) }
  cat(sprintf("  fitting gam %s ...\n", nm)); t0 <- Sys.time()
  m <- gam(as.formula(form), data = d, family = scat, method = "ML", gamma = 1.4)
  cat(sprintf("    %.1f min\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  o <- list(aic = AIC(m), sd_slope = sd_of(m, "s(loglen_c,tripf)"),
            edf_slope = edf_of(m, "s(loglen_c,tripf)"),
            sd_int = sd_of(m, "s(tripf)"), edf_int = edf_of(m, "s(tripf)"),
            fitted = if (nm == "base") as.numeric(m$fitted.values) else NULL,
            resid  = if (nm == "base") as.numeric(m$y - m$fitted.values) else NULL)
  saveRDS(o, f); o
}
g_base  <- run_gam("base",  F_BASE)
g_slope <- run_gam("slope", F_SLOPE)

cat("\n=== observed: do trips differ in the exponent? (gam ML) ===\n")
cat(sprintf("  dAIC for adding a trip random slope: %+.1f\n", g_slope$aic - g_base$aic))
cat(sprintf("  trip slope: edf %.2f on %d levels, SD of b across trips %.4f\n",
            g_slope$edf_slope, nlevels(d$tripf), g_slope$sd_slope))
cat(sprintf("  trip intercept for comparison: edf %.2f, SD %.4f (%.2f%% in weight)\n",
            g_slope$edf_int, g_slope$sd_int, 100*(exp(g_slope$sd_int) - 1)))

# same comparison under bam, so the power curve is in the same units
bam_fit <- function(dat) {
  a <- try(bam(as.formula(F_BASE),  data = dat, family = scat,
               method = "fREML", discrete = TRUE, gamma = 1.4), silent = TRUE)
  b <- try(bam(as.formula(F_SLOPE), data = dat, family = scat,
               method = "fREML", discrete = TRUE, gamma = 1.4), silent = TRUE)
  if (inherits(a, "try-error") || inherits(b, "try-error")) return(NA_real_)
  AIC(b) - AIC(a)
}
OBSF <- file.path(JOBDIR, paste0("observed_bam_", KEY, ".rds"))
if (file.exists(OBSF)) { d_obs_bam <- readRDS(OBSF) } else {
  cat("\n  recomputing the observed comparison under bam ...\n")
  d_obs_bam <- bam_fit(d); saveRDS(d_obs_bam, OBSF)
}
cat(sprintf("  observed dAIC under bam (comparable with the curve below): %+.1f\n", d_obs_bam))

# ------------------------------------------------------------------------------
# 2. power: simulate trips differing in b by a known amount
# ------------------------------------------------------------------------------
one_sim <- function(job) {
  .libPaths(LIB); suppressMessages({library(mgcv); library(dplyr)})
  set.seed(job$seed)
  dd <- D
  u <- rnorm(nlevels(dd$tripf), 0, job$sigma)          # per-trip departure in b
  names(u) <- levels(dd$tripf)
  dd$logwt <- FIT + u[as.character(dd$tripf)] * dd$loglen_c +
              sample(RES, length(RES), replace = TRUE)
  a <- try(bam(as.formula(FB), data = dd, family = scat,
               method = "fREML", discrete = TRUE, gamma = 1.4), silent = TRUE)
  b <- try(bam(as.formula(FS), data = dd, family = scat,
               method = "fREML", discrete = TRUE, gamma = 1.4), silent = TRUE)
  if (inherits(a, "try-error") || inherits(b, "try-error")) return(NULL)
  labs <- vapply(b$smooth, function(z) z$label, character(1))
  i <- match("s(loglen_c,tripf)", labs)
  data.frame(sigma = job$sigma, rep = job$rep, daic = AIC(b) - AIC(a),
             sd_hat = if (is.na(i)) NA_real_ else
               sd(coef(b)[b$smooth[[i]]$first.para:b$smooth[[i]]$last.para]))
}

SIMF <- file.path(JOBDIR, paste0("power_", KEY, ".rds"))
if (file.exists(SIMF)) { sim <- readRDS(SIMF); cat("\n  (power simulation cached)\n") } else {
  jobs <- unlist(lapply(SIGMAS, function(s)
    lapply(1:NREP, function(i) list(sigma = s, rep = i,
                                    seed = round(1e5*s) + i))), recursive = FALSE)
  cat(sprintf("\npower simulation: %d datasets x 2 fits on %d workers ...\n",
              length(jobs), NWORKER))
  cl <- makeCluster(NWORKER)
  clusterExport(cl, c("D", "FIT", "RES", "FB", "FS", "LIB"),
                envir = list2env(list(D = d, FIT = g_base$fitted, RES = g_base$resid,
                                      FB = F_BASE, FS = F_SLOPE, LIB = LIB)))
  t0 <- Sys.time()
  sim <- bind_rows(Filter(Negate(is.null), parLapplyLB(cl, jobs, one_sim)))
  stopCluster(cl)
  cat(sprintf("  %.1f min\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  saveRDS(sim, SIMF)
}

pw <- sim %>% group_by(sigma) %>%
  summarise(n = dplyr::n(), detected = mean(daic < -2),
            median_daic = median(daic), sd_hat = median(sd_hat, na.rm = TRUE),
            .groups = "drop")
cat("\n=== power to detect trips differing in the exponent ===\n")
cat("    (detection = dAIC < -2 for the trip slope term; 60 simulated datasets each)\n")
print(as.data.frame(pw %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)
cat(sprintf("\n  false positive rate at sigma_b = 0: %.2f\n", pw$detected[pw$sigma == 0]))

# the smallest simulated sigma detected at least 80% of the time
det80 <- pw$sigma[pw$detected >= 0.8]
bound <- if (length(det80)) min(det80) else NA_real_
cat(sprintf("  smallest sigma_b detected in >=80%% of simulations: %s\n",
            ifelse(is.na(bound), "none of those tried", sprintf("%.3f", bound))))

if (!is.na(bound)) cat(sprintf("\n  smallest trip-level SD of b detected in at least 80%% of simulated datasets: %.2f\n", bound))

write_csv(pw,  file.path(OUT, "TableR80_trip_slope_power.csv"))
saveRDS(list(observed = list(gam_daic = g_slope$aic - g_base$aic,
                             bam_daic = d_obs_bam,
                             sd_slope = g_slope$sd_slope,
                             edf_slope = g_slope$edf_slope),
             power = pw, sim = sim, bound = bound),
        file.path(OUT, "trip_slope_power.rds"))
message("51_trip_slope_power.R complete")
