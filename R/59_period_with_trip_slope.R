# ==============================================================================
# 59_period_with_trip_slope.R
# -- the two periods under equation (3)
#
# Sections 4.4 and 4.9, Tables 8 and 9, Supplementary Text S2.2. The RGG analysis
# dataset (2009-2014, 45_) and the analysis dataset (2015-2022, 32_), each fitted
# with equation (3) with and without the trip slope. Gives a, b, and SE(b) for each
# period, the difference between periods, and the trip-slope SD in each.
# ENGINE: gam(REML), scaled-t, gamma = 1 (section 3.4). TIMING: four fits, 10-20 min.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
set.seed(20260831)

JOBDIR <- file.path(OUT, "period_slope_jobs")
if (!dir.exists(JOBDIR)) dir.create(JOBDIR, recursive = TRUE)

prep <- function(x) {
  x <- as.data.frame(x)
  x$tripf <- factor(x$tripf); x$obs_name <- factor(x$obs_name); x$sexf <- factor(x$sexf)
  x$loglen_c <- x$loglen - mean(x$loglen)
  x
}
rgt <- prep(readRDS(file.path(OUT, "final_dataset.rds"))$d)
rgg <- prep(readRDS(file.path(OUT, "rgg_dataset.rds"))$d)
DAT <- list(RGG = rgg, RGT = rgt)
for (p in names(DAT))
  cat(sprintf("%s: %d fish | %d trips | %d observers | %.1f fish/trip\n", p,
              nrow(DAT[[p]]), nlevels(DAT[[p]]$tripf), nlevels(DAT[[p]]$obs_name),
              nrow(DAT[[p]])/nlevels(DAT[[p]]$tripf)))

F_BASE  <- "logwt ~ loglen + s(obs_name, bs='re') + s(tripf, bs='re') + sexf"
F_SLOPE <- paste(F_BASE, "+ s(loglen_c, tripf, bs='re')")

KEY <- script_key("59_period_with_trip_slope.R", sapply(DAT, nrow))   # cache key: this code and these data
run <- function(period, slope) {
  nm <- paste0(period, ifelse(slope, "_slope", "_base"))
  f <- file.path(JOBDIR, paste0(nm, "_", KEY, ".rds"))
  if (file.exists(f)) { cat(sprintf("  %s: cached\n", nm)); return(readRDS(f)) }
  cat(sprintf("  fitting %s ...\n", nm)); t0 <- Sys.time()
  m <- gam(as.formula(ifelse(slope, F_SLOPE, F_BASE)), data = DAT[[period]],
           family = scat, method = "REML", gamma = 1)
  cat(sprintf("    %.1f min\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  cf <- coef(m); se <- summary(m)$se
  sdsl <- NA_real_; sdint <- NA_real_
  labs <- vapply(m$smooth, function(z) z$label, character(1))
  gi <- function(lab) { i <- match(lab, labs); if (is.na(i)) NA_real_ else
    sd(cf[m$smooth[[i]]$first.para:m$smooth[[i]]$last.para]) }
  o <- list(period = period, slope = slope,
            b = unname(cf["loglen"]), se = unname(se["loglen"]),
            a = unname(exp(cf["(Intercept)"])),
            sd_trip_int = gi("s(tripf)"), sd_obs_int = gi("s(obs_name)"),
            sd_trip_slope = gi("s(loglen_c,tripf)"),
            n = nrow(DAT[[period]]), trips = nlevels(DAT[[period]]$tripf))
  saveRDS(o, f); o
}
fits <- list()
for (p in c("RGG", "RGT")) for (s in c(FALSE, TRUE))
  fits[[paste0(p, s)]] <- run(p, s)

# 46_'s standard errors from resampling trips, for the three-way comparison
BOOT <- with(readRDS(file.path(OUT, "period_bootstrap.rds"))$summ, setNames(se_boot, period))

cat("\n=== b by period: three routes to a standard error ===\n")
tab <- bind_rows(lapply(c("RGG", "RGT"), function(p) {
  b0 <- fits[[paste0(p, "FALSE")]]; b1 <- fits[[paste0(p, "TRUE")]]
  tibble(period = p, n = b0$n, trips = b0$trips,
         b_nominal = b0$b, se_nominal = b0$se,
         b_slope = b1$b, se_slope = b1$se,
         se_bootstrap = BOOT[[p]],
         inflation_model = b1$se/b0$se, inflation_boot = BOOT[[p]]/b0$se)
}))
print(as.data.frame(tab %>% mutate(across(where(is.numeric), ~round(.x, 4)))),
      row.names = FALSE)
cat("\n  The model-based and bootstrap standard errors are two independent routes to\n")
cat("  the same quantity. Agreement between them is the point.\n")

cat("\n=== the period difference under each treatment ===\n")
g0 <- fits$RGGFALSE; t0_ <- fits$RGTFALSE
g1 <- fits$RGGTRUE;  t1  <- fits$RGTTRUE
d_nom  <- (t0_$b - g0$b)/sqrt(g0$se^2 + t0_$se^2)
d_boot <- (t0_$b - g0$b)/sqrt(BOOT[["RGG"]]^2 + BOOT[["RGT"]]^2)
d_mod  <- (t1$b  - g1$b )/sqrt(g1$se^2 + t1$se^2)
cat(sprintf("  difference in b: %+.4f (nominal fits), %+.4f (with trip slopes)\n",
            t0_$b - g0$b, t1$b - g1$b))
cat(sprintf("  nominal standard errors        : %.1f sigma\n", abs(d_nom)))
cat(sprintf("  trip-block bootstrap (46_)     : %.1f sigma\n", abs(d_boot)))
cat(sprintf("  trip slopes modelled           : %.1f sigma\n", abs(d_mod)))

cat("\n=== variation in the exponent, by period ===\n")
cat(sprintf("  RGG: trip slope SD %.4f | trip intercept %.2f%% | observer intercept %.2f%%\n",
            g1$sd_trip_slope, 100*(exp(g1$sd_trip_int)-1), 100*(exp(g1$sd_obs_int)-1)))
cat(sprintf("  RGT: trip slope SD %.4f | trip intercept %.2f%% | observer intercept %.2f%%\n",
            t1$sd_trip_slope, 100*(exp(t1$sd_trip_int)-1), 100*(exp(t1$sd_obs_int)-1)))
cat(sprintf("  ratio RGG/RGT for the trip-slope SD: %.2f\n", g1$sd_trip_slope / t1$sd_trip_slope))

agree <- max(abs(tab$se_slope - tab$se_bootstrap)/tab$se_bootstrap)
cat(sprintf("\n  model-based and bootstrap standard errors of b differ by at most %.0f%%\n", 100*agree))

write_csv(tab, file.path(OUT, "TableR90_period_with_trip_slope.csv"))
saveRDS(list(tab = tab, fits = fits,
             sigma = c(nominal = d_nom, bootstrap = d_boot, modelled = d_mod)),
        file.path(OUT, "period_with_trip_slope.rds"))
message("59_period_with_trip_slope.R complete")
