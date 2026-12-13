# ==============================================================================
# 57_regional_with_trip_slope.R
# -- regional exponents with trip slopes
#
# Section 4.3, Tables 5 and 9. Analysis dataset. Equation (3) fitted region by
# region, with and without the trip slope, and each regional b compared with the
# pooled b; then one model with a region-by-length interaction and trip slopes,
# which tests whether regions differ in b within a single likelihood.
# ENGINE: gam, scaled-t, gamma = 1 (equation (3) has no smooth terms; section 3.4):
# REML for the regional fits, ML for the interaction. TIMING: regions in parallel
# on 6 workers plus one larger fit, 15-30 min.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
library(parallel)
set.seed(20260831)

JOBDIR <- file.path(OUT, "regional_slope_jobs")
if (!dir.exists(JOBDIR)) dir.create(JOBDIR, recursive = TRUE)
NWORKER <- 6

d <- readRDS(file.path(OUT, "final_dataset.rds"))$d
d <- d %>% mutate(obs_name = factor(obs_name), tripf = factor(tripf),
                  sexf = factor(sexf), region = factor(region),
                  loglen_c = loglen - mean(loglen)) %>% as.data.frame()
cat(sprintf("%d fish | %d trips | %d regions\n",
            nrow(d), nlevels(d$tripf), nlevels(d$region)))

F_BASE  <- "logwt ~ loglen + s(obs_name, bs='re') + s(tripf, bs='re') + sexf"
F_SLOPE <- paste(F_BASE, "+ s(loglen_c, tripf, bs='re')")

# ------------------------------------------------------------------------------
# 1. per region, with and without a trip slope
# ------------------------------------------------------------------------------
one_fit <- function(job) {
  .libPaths(LIB); suppressMessages({library(mgcv); library(dplyr)})
  dd <- if (job$region == "All") D else D[as.character(D$region) == job$region, ]
  dd <- droplevels(dd)
  if (n_distinct(dd$tripf) < 5 || nrow(dd) < 150) return(NULL)
  f <- if (job$slope) FS else FB
  m <- try(gam(as.formula(f), data = dd, family = scat, method = "REML", gamma = 1),
           silent = TRUE)
  if (inherits(m, "try-error")) return(NULL)
  cf <- coef(m); se <- summary(m)$se
  sdsl <- NA_real_
  if (job$slope) {
    labs <- vapply(m$smooth, function(z) z$label, character(1))
    i <- match("s(loglen_c,tripf)", labs)
    if (!is.na(i)) sdsl <- sd(cf[m$smooth[[i]]$first.para:m$smooth[[i]]$last.para])
  }
  data.frame(region = job$region, slope = job$slope,
             n = nrow(dd), trips = n_distinct(dd$tripf),
             a = unname(exp(cf["(Intercept)"])), b = unname(cf["loglen"]),
             b_SE = unname(se["loglen"]), sd_trip_slope = sdsl)
}

regs <- d %>% count(region) %>% filter(n >= 150) %>% pull(region) %>% as.character()
KEY <- script_key("57_regional_with_trip_slope.R", nrow(d))   # cache key: this code and these data
RF <- file.path(JOBDIR, paste0("per_region_", KEY, ".rds"))
if (file.exists(RF)) { pr <- readRDS(RF); cat("  (per-region cached)\n") } else {
  jobs <- unlist(lapply(c("All", regs), function(r)
    lapply(c(FALSE, TRUE), function(s) list(region = r, slope = s))), recursive = FALSE)
  cat(sprintf("\n%d regional fits on %d workers ...\n", length(jobs), NWORKER))
  cl <- makeCluster(NWORKER)
  clusterExport(cl, c("D", "FB", "FS", "LIB"),
                envir = list2env(list(D = d, FB = F_BASE, FS = F_SLOPE, LIB = LIB)))
  t0 <- Sys.time()
  pr <- bind_rows(Filter(Negate(is.null), parLapplyLB(cl, jobs, one_fit)))
  stopCluster(cl)
  cat(sprintf("  %.1f min\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  saveRDS(pr, RF)
}

pool <- pr %>% filter(region == "All")
cmp <- pr %>% filter(region != "All") %>%
  left_join(pool %>% select(slope, b_pool = b, se_pool = b_SE), by = "slope") %>%
  mutate(z = (b - b_pool) / sqrt(b_SE^2 + se_pool^2),
         p = 2*pnorm(-abs(z)))
cat("\n=== regional b, with and without a trip slope ===\n")
for (s in c(FALSE, TRUE)) {
  cat(sprintf("\n  --- %s trip slope ---   pooled b = %.4f (SE %.4f)\n",
              ifelse(s, "WITH", "WITHOUT"),
              pool$b[pool$slope == s], pool$b_SE[pool$slope == s]))
  z <- cmp %>% filter(slope == s) %>%
    select(region, n, trips, b, b_SE, z, p) %>%
    mutate(across(where(is.numeric), ~round(.x, 4)))
  print(as.data.frame(z), row.names = FALSE)
  cat(sprintf("    regions with p < 0.05: %d of %d (%s)\n",
              sum(z$p < 0.05), nrow(z),
              paste(z$region[z$p < 0.05], collapse = ", ")))
}
w <- cmp %>% select(region, slope, b, b_SE, p) %>%
  tidyr::pivot_wider(names_from = slope, values_from = c(b, b_SE, p),
                     names_prefix = "slope")
cat("\n  standard error inflation by region:\n")
print(as.data.frame(w %>% mutate(infl = b_SE_slopeTRUE / b_SE_slopeFALSE) %>%
  select(region, b_SE_slopeFALSE, b_SE_slopeTRUE, infl, p_slopeFALSE, p_slopeTRUE) %>%
  mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

# ------------------------------------------------------------------------------
# 2. one model: does region modify b at all, with trip slopes present?
# ------------------------------------------------------------------------------
IF <- file.path(JOBDIR, paste0("interaction_", KEY, ".rds"))
if (file.exists(IF)) { itx <- readRDS(IF); cat("\n  (interaction cached)\n") } else {
  cat("\nfitting the region-by-length interaction, with and without trip slopes ...\n")
  itx <- list()
  for (s in c(FALSE, TRUE)) {
    base <- paste("logwt ~ loglen + region + s(obs_name, bs='re') + s(tripf, bs='re') + sexf",
                  if (s) "+ s(loglen_c, tripf, bs='re')" else "")
    full <- paste("logwt ~ loglen * region + s(obs_name, bs='re') + s(tripf, bs='re') + sexf",
                  if (s) "+ s(loglen_c, tripf, bs='re')" else "")
    t0 <- Sys.time()
    m0 <- gam(as.formula(base), data = d, family = scat, method = "ML", gamma = 1)
    m1 <- gam(as.formula(full), data = d, family = scat, method = "ML", gamma = 1)
    cat(sprintf("  slope=%s: %.1f min | dAIC for region-by-length %+.1f\n",
                s, as.numeric(difftime(Sys.time(), t0, units="mins")), AIC(m1)-AIC(m0)))
    itx[[as.character(s)]] <- list(daic = AIC(m1) - AIC(m0),
                                   ptab = summary(m1)$p.table)
  }
  saveRDS(itx, IF)
}
cat("\n=== does region modify the exponent? (single model, ML) ===\n")
cat(sprintf("  WITHOUT trip slope: dAIC for the region-by-length interaction %+.1f\n",
            itx[["FALSE"]]$daic))
cat(sprintf("  WITH    trip slope: dAIC for the region-by-length interaction %+.1f\n",
            itx[["TRUE"]]$daic))

n0 <- sum(cmp$p[cmp$slope == FALSE] < 0.05); n1 <- sum(cmp$p[cmp$slope == TRUE] < 0.05)
cat(sprintf("\n  regions differing from pooled at p < 0.05: %d without a trip slope, %d with one\n", n0, n1))

write_csv(pr,  file.path(OUT, "TableR87_regional_with_trip_slope.csv"))
write_csv(cmp, file.path(OUT, "TableR88_regional_vs_pooled_slope.csv"))
saveRDS(list(per_region = pr, comparison = cmp, interaction = itx),
        file.path(OUT, "regional_with_trip_slope.rds"))
message("57_regional_with_trip_slope.R complete")
