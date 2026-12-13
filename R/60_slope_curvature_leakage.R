# ==============================================================================
# 60_slope_curvature_leakage.R
# -- is the trip slope partly the curvature of the population relationship?
#
# Section 4.6.2. Analysis dataset. Because the relationship is curved, a trip that
# sampled only small or only large fish has a different local slope even with no
# difference in the fish. Three checks: the predicted trip slopes regressed on each
# trip's mean length and length range, with the correlation between slope and
# intercept; a refit on the common length window 90-160 cm; and a refit with length
# centred within each trip.
# ENGINE: bam(discrete = TRUE), gamma = 1.4; only comparisons are reported.
# TIMING: a few minutes.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
set.seed(20260831)

JOBDIR <- file.path(OUT, "leakage_jobs")
if (!dir.exists(JOBDIR)) dir.create(JOBDIR, recursive = TRUE)

d <- readRDS(file.path(OUT, "final_dataset.rds"))$d
d <- d %>% mutate(obs_name = factor(obs_name), tripf = factor(tripf),
                  sexf = factor(sexf), yrf = factor(yrf),
                  loglen_c = loglen - mean(loglen)) %>%
  group_by(tripf) %>% mutate(loglen_w = loglen - mean(loglen)) %>%  # within-trip
  ungroup() %>% as.data.frame()

SP <- "te(lon, lat, mon, k = c(6,6,4), bs = c('cr','cr','cc'))"
RE <- "s(obs_name, bs='re') + s(tripf, bs='re')"
fit <- function(slopevar, dat) {
  f <- paste("logwt ~ s(loglen, k=20) +", RE,
             sprintf("+ s(%s, tripf, bs='re')", slopevar), "+ sexf +", SP, "+ yrf")
  bam(as.formula(f), data = dat, family = scat, method = "fREML", discrete = TRUE, gamma = 1.4)
}
blups <- function(m, lab) {
  labs <- vapply(m$smooth, function(z) z$label, character(1))
  i <- match(lab, labs); if (is.na(i)) return(NULL)
  b <- coef(m)[m$smooth[[i]]$first.para:m$smooth[[i]]$last.para]
  setNames(as.numeric(b), levels(m$model$tripf))
}

cat("fitting the global-centred model ...\n"); t0 <- Sys.time()
m_g <- fit("loglen_c", d)
cat(sprintf("  %.2f min\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
sl <- blups(m_g, "s(loglen_c,tripf)")
it <- blups(m_g, "s(tripf)")

ti <- d %>% group_by(tripf) %>%
  summarise(n = dplyr::n(), mean_ll = mean(loglen), sd_ll = sd(loglen),
            rng = diff(range(length)), meanlen = mean(length), .groups = "drop") %>%
  mutate(slope = sl[as.character(tripf)], intercept = it[as.character(tripf)])

# ---- 1. does the trip slope track where the trip sits on the length axis? -----
cat("\n=== 1. is the trip slope explained by the trip's length composition? ===\n")
cat(sprintf("  trip slope SD (global centring): %.4f\n", sd(ti$slope, na.rm = TRUE)))
cat(sprintf("  cor(slope, trip mean length)   : %+.3f\n",
            cor(ti$slope, ti$mean_ll, use = "complete.obs")))
cat(sprintf("  cor(slope, trip length range)  : %+.3f\n",
            cor(ti$slope, ti$rng, use = "complete.obs")))
cat(sprintf("  cor(slope, trip intercept)     : %+.3f   <- the centring artefact\n",
            cor(ti$slope, ti$intercept, use = "complete.obs")))
lmfit <- lm(slope ~ mean_ll + rng, data = ti)
cat(sprintf("  R^2 of slope on mean length + range: %.3f (p = %.3g)\n",
            summary(lmfit)$r.squared,
            pf(summary(lmfit)$fstatistic[1], summary(lmfit)$fstatistic[2],
               summary(lmfit)$fstatistic[3], lower.tail = FALSE)))
cat(sprintf("  residual SD after removing that: %.4f (%.0f%% of the raw SD)\n",
            sd(residuals(lmfit)), 100*sd(residuals(lmfit))/sd(ti$slope, na.rm = TRUE)))

# ---- 2. a common length window --------------------------------------------
WIN <- c(90, 160)
dw <- d %>% filter(length >= WIN[1], length <= WIN[2]) %>%
  group_by(tripf) %>% filter(dplyr::n() >= 20, sd(loglen) > 0.02) %>% ungroup() %>%
  droplevels() %>% mutate(loglen_c = loglen - mean(loglen)) %>%
  group_by(tripf) %>% mutate(loglen_w = loglen - mean(loglen)) %>% ungroup() %>%
  as.data.frame()
cat(sprintf("\n=== 2. restricted to %d-%d cm: %d fish, %d trips ===\n",
            WIN[1], WIN[2], nrow(dw), nlevels(dw$tripf)))
m_w <- fit("loglen_c", dw)
sw <- blups(m_w, "s(loglen_c,tripf)")
cat(sprintf("  trip slope SD on the common window: %.4f (full range gave %.4f)\n",
            sd(sw, na.rm = TRUE), sd(ti$slope, na.rm = TRUE)))

# ---- 3. within-trip centring ------------------------------------------------
cat("\n=== 3. length centred WITHIN each trip (slope and intercept decoupled) ===\n")
m_w2 <- fit("loglen_w", d)
sw2 <- blups(m_w2, "s(loglen_w,tripf)")
it2 <- blups(m_w2, "s(tripf)")
cat(sprintf("  trip slope SD: %.4f (global centring gave %.4f)\n",
            sd(sw2, na.rm = TRUE), sd(ti$slope, na.rm = TRUE)))
cat(sprintf("  cor(slope, intercept) now %+.3f (was %+.3f)\n",
            cor(sw2, it2, use = "complete.obs"),
            cor(ti$slope, ti$intercept, use = "complete.obs")))
cat(sprintf("  cor(slope, trip mean length) now %+.3f\n",
            cor(sw2[as.character(ti$tripf)], ti$mean_ll, use = "complete.obs")))

res <- tibble(
  parameterisation = c("global centring", "common window 90-160", "within-trip centring"),
  sd_trip_slope = c(sd(ti$slope, na.rm=TRUE), sd(sw, na.rm=TRUE), sd(sw2, na.rm=TRUE)),
  n_trips = c(sum(!is.na(ti$slope)), sum(!is.na(sw)), sum(!is.na(sw2))))
cat("\n=== summary ===\n")
print(as.data.frame(res %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)

keep <- sd(sw2, na.rm=TRUE) / sd(ti$slope, na.rm=TRUE)
cat(sprintf("\n  within-trip centring retains %.0f%% of the globally centred slope SD\n", 100*keep))

write_csv(res, file.path(OUT, "TableR91_slope_leakage.csv"))
write_csv(ti,  file.path(OUT, "TableR92_trip_slope_vs_length.csv"))
saveRDS(list(res = res, trips = ti), file.path(OUT, "slope_curvature_leakage.rds"))
message("60_slope_curvature_leakage.R complete")
