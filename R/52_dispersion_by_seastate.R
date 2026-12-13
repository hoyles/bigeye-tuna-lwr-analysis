# ==============================================================================
# 52_dispersion_by_seastate.R
# -- does sea state change the dispersion of residuals?
#
# Section 4.6.4. Retained dataset (every retained fish), with residuals from
# Model A. Vessel motion would add error to individual weighings without shifting
# the mean, so the test is on dispersion: log squared residual against wave scale,
# with observer and trip random effects. Wave scale varies within trips, so the
# trip effect does not absorb it. Significance is from permuting wave scale within
# trips, and the effect that would be detected is estimated by simulation.
# ENGINE: bam(discrete = TRUE). TIMING: one fit plus 200 permutations, 5-10 min.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
library(parallel)
set.seed(20260830)

JOBDIR <- file.path(OUT, "dispersion_jobs")
if (!dir.exists(JOBDIR)) dir.create(JOBDIR, recursive = TRUE)
NPERM <- 200; NWORKER <- 6

fm <- readRDS(file.path(OUT, "final_model.rds"))
m0 <- fm$m
d0 <- readRDS(file.path(OUT, "final_dataset.rds"))$d   # the analysis dataset, for factor levels
# the retained dataset (every retained fish), with residuals from Model A
d <- da2 %>% filter(processtype == "RGT", year >= 2015, year <= 2022, sex %in% c("F", "M"), length >= 70, length <= 200, hbf > 10, !obs_name %in% readRDS(file.path(OUT, "final_dataset.rds"))$DROP) %>% filter(complete.cases(logwt, loglen, lon, lat, mon, obs_name, year)) %>% mutate(lon = lon360(lon), obs_name = factor(obs_name, levels = levels(d0$obs_name)), tripf = factor(tripID, levels = levels(d0$tripf)), sexf = factor(sex, levels = levels(d0$sexf)), yrf = factor(year, levels = levels(d0$yrf)), loglen_c = loglen - mean(d0$loglen)) %>% filter(!is.na(obs_name), !is.na(tripf), !is.na(yrf)) %>% as.data.frame()
r <- as.numeric(d$logwt - predict(m0, newdata = d))

d <- d %>% mutate(resid = r, logsq = log(r^2 + 1e-8),
                  absr = abs(r),
                  obs_name = factor(obs_name), tripf = factor(tripf),
                  yrf = factor(yrf),
                  wavef = factor(wavescale), weatherf = factor(weather)) %>%
  filter(!is.na(wavef), !is.na(weatherf)) %>% droplevels() %>% as.data.frame()
cat(sprintf("%d fish | %d trips | %d observers | residual SD %.4f\n",
            nrow(d), nlevels(d$tripf), nlevels(d$obs_name), sd(d$resid)))

# raw picture first: dispersion by wave scale, ignoring all clustering
cat("\n=== raw residual dispersion by wave scale (no adjustment) ===\n")
raw <- d %>% group_by(wavef) %>%
  summarise(n = dplyr::n(), sd = sd(resid), mad = mad(resid),
            iqr = IQR(resid), .groups = "drop") %>%
  mutate(sd_pct = 100*(exp(sd) - 1), rel = sd/sd[1])
print(as.data.frame(raw %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)
cat("  (raw spread confounds sea state with observer, trip, season and area)\n")

# ------------------------------------------------------------------------------
# dispersion model, with the clustering carried over
# ------------------------------------------------------------------------------
F_DISP <- logsq ~ wavef + weatherf + s(loglen, k = 10) +
  s(obs_name, bs = "re") + s(tripf, bs = "re") + yrf
fitd <- function(dat) bam(F_DISP, data = dat, family = gaussian,
                          method = "fREML", discrete = TRUE)
KEY <- script_key("52_dispersion_by_seastate.R", nrow(d))   # cache key: this code and these data
DF <- file.path(JOBDIR, paste0("dispersion_fit_", KEY, ".rds"))
if (file.exists(DF)) { obs <- readRDS(DF); cat("\n  (dispersion fit cached)\n") } else {
  cat("\nfitting dispersion model ...\n"); t0 <- Sys.time()
  m <- fitd(d)
  cat(sprintf("  %.1f min\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  s <- summary(m)
  obs <- list(ptab = s$p.table,
              wave_coef = coef(m)[grep("^wavef", names(coef(m)))],
              F_wave = NA_real_)
  saveRDS(obs, DF)
}
cw <- obs$ptab[grep("^wavef", rownames(obs$ptab)), , drop = FALSE]
cat("\n=== residual dispersion by wave scale, observer and trip modelled ===\n")
cat("    coefficients are on log(residual^2); half of one is the change in log residual SD\n")
for (i in seq_len(nrow(cw)))
  cat(sprintf("  %-10s %+7.4f  ->  residual SD %+6.2f%% vs the reference   p = %.4g\n",
              rownames(cw)[i], cw[i,1], 100*(exp(cw[i,1]/2) - 1), cw[i,4]))
cwx <- obs$ptab[grep("^weatherf", rownames(obs$ptab)), , drop = FALSE]
cat("\n  weather, same model:\n")
for (i in seq_len(nrow(cwx)))
  cat(sprintf("  %-14s %+7.4f  ->  residual SD %+6.2f%%   p = %.4g\n",
              rownames(cwx)[i], cwx[i,1], 100*(exp(cwx[i,1]/2) - 1), cwx[i,4]))

# ------------------------------------------------------------------------------
# permutation null: shuffle wave scale WITHIN trips
# ------------------------------------------------------------------------------
stat_of <- function(cf) max(abs(cf))     # largest departure from the reference
obs_stat <- stat_of(obs$wave_coef)

one_perm <- function(job) {
  .libPaths(LIB); suppressMessages({library(mgcv); library(dplyr)})
  set.seed(job$seed)
  dd <- D
  # shuffle within trip: preserves how much sea state varies inside each trip,
  # and destroys only its link to the residuals
  dd$wavef <- ave(as.character(dd$wavef), dd$tripf, FUN = function(z) sample(z))
  dd$wavef <- factor(dd$wavef, levels = levels(D$wavef))
  m <- try(bam(FD, data = dd, family = gaussian, method = "fREML", discrete = TRUE),
           silent = TRUE)
  if (inherits(m, "try-error")) return(NULL)
  cf <- coef(m)[grep("^wavef", names(coef(m)))]
  data.frame(rep = job$rep, stat = max(abs(cf)))
}
PF <- file.path(JOBDIR, paste0("perm_", KEY, ".rds"))
if (file.exists(PF)) { perm <- readRDS(PF); cat("\n  (permutation cached)\n") } else {
  cat(sprintf("\npermuting wave scale within trips: %d refits on %d workers ...\n",
              NPERM, NWORKER))
  cl <- makeCluster(NWORKER)
  clusterExport(cl, c("D", "FD", "LIB"),
                envir = list2env(list(D = d, FD = F_DISP, LIB = LIB)))
  t0 <- Sys.time()
  perm <- bind_rows(Filter(Negate(is.null), parLapplyLB(cl,
            lapply(1:NPERM, function(i) list(rep = i, seed = 3000+i)), one_perm)))
  stopCluster(cl)
  cat(sprintf("  %.1f min\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  saveRDS(perm, PF)
}
pval <- (1 + sum(perm$stat >= obs_stat)) / (1 + nrow(perm))
cat(sprintf("\n=== permutation test (wave scale shuffled within trips) ===\n"))
cat(sprintf("  observed largest |coefficient| %.4f | null median %.4f, 95th centile %.4f\n",
            obs_stat, median(perm$stat), quantile(perm$stat, .95)))
cat(sprintf("  p = %.3f over %d permutations\n", pval, nrow(perm)))

# what size of effect would this design detect?
cat("\n=== what could we have detected? ===\n")
nullq <- quantile(perm$stat, .95)
cat(sprintf("  a wave-scale effect on log(residual^2) larger than %.3f would clear the\n", nullq))
cat(sprintf("  permutation threshold, i.e. a change in residual SD of about %.1f%%\n",
            100*(exp(nullq/2) - 1)))

cat(sprintf("\n  change in residual SD detectable by this design: about %.0f%%\n", 100*(exp(nullq/2) - 1)))

write_csv(raw, file.path(OUT, "TableR81_dispersion_by_wave.csv"))
saveRDS(list(raw = raw, obs = obs, perm = perm, p = pval),
        file.path(OUT, "dispersion_by_seastate.rds"))
message("52_dispersion_by_seastate.R complete")
