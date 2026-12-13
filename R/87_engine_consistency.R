# ==============================================================================
# 87_engine_consistency.R
# -- maximum likelihood estimates for three comparisons
#
# Sections 4.6.2, 4.8, and 4.9. Puts three results on Model A's engine (gam ML),
# with standard deviations as estimated SDs (gam.vcomp):
#   A  the 2009-2014 Model A fit saved by 45_: estimated observer, trip, and
#      trip-slope SDs. No fitting.
#   B  the targeting-cluster fits saved by 35_: the largest change in predicted
#      weight over 90-160 cm. No fitting.
#   C  Model A + s(loglen_c, obs_name, bs = "re"), analysis dataset: estimated SDs
#      of the trip and observer slopes. One fit.
# ENGINE: gam(ML), scaled-t, gamma = 1.4. TIMING: C takes 15-25 min on one core.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
suppressMessages(library(digest))
pct  <- function(s) 100 * (exp(s) - 1)
vcsd <- function(m, lab) { v <- gam.vcomp(m); v <- if (is.list(v)) v$vc else v; unname(v[lab, "std.dev"]) }
blsd <- function(m, lab) { labs <- vapply(m$smooth, function(z) z$label, ""); i <- match(lab, labs)
  sd(coef(m)[m$smooth[[i]]$first.para:m$smooth[[i]]$last.para]) }
out <- list()

# ---------------------------------------------------------------- A: RGG SDs
fA <- list.files(file.path(OUT, "rgg_jobs"), "^rgg_smooth_.*_ML\\.rds$", full.names = TRUE)
stopifnot(length(fA) == 1)
mR  <- readRDS(fA)
mA  <- readRDS(file.path(OUT, "final_model.rds"))$m
stopifnot(mA$method == "ML", mR$method == "ML")
A <- data.frame(period = c("2009-2014 (RGG)", "2015-2022 (RGT)"),
                n = c(nrow(mR$model), nrow(mA$model)),
                obs_est = pct(c(vcsd(mR, "s(obs_name)"), vcsd(mA, "s(obs_name)"))),
                trip_est = pct(c(vcsd(mR, "s(tripf)"), vcsd(mA, "s(tripf)"))),
                obs_pred = pct(c(blsd(mR, "s(obs_name)"), blsd(mA, "s(obs_name)"))),
                trip_pred = pct(c(blsd(mR, "s(tripf)"), blsd(mA, "s(tripf)"))))
cat("=== A: observer and trip SDs by period, Model A, gam ML (%; est = gam.vcomp, pred = SD of predicted effects) ===\n")
print(A, row.names = FALSE, digits = 4)
out$A <- A

# ---------------------------------------------------------------- B: targeting, ML
m0 <- readRDS(saved_fit("cluster_jobs", "^m0_.*_ML\\.rds$")); m1 <- readRDS(saved_fit("cluster_jobs", "^m1_.*_ML\\.rds$"))   # 35_
r0 <- readRDS(saved_fit("cluster_jobs", "^m0_.*_REML\\.rds$")); r1 <- readRDS(saved_fit("cluster_jobs", "^m1_.*_REML\\.rds$"))
dd <- m1$model
LENS <- c(90, 100, 120, 140, 160)                      # 35_'s grid
fd <- readRDS(file.path(OUT, "final_dataset.rds"))$d
pred <- function(mm, withC) {
  nd <- data.frame(loglen = log(LENS), loglen_c = log(LENS) - mean(fd$loglen),
                   lat = median(fd$lat), lon = median(fd$lon), mon = 6,
                   sexf = factor("F", levels = levels(dd$sexf)),
                   yrf = factor(levels(dd$yrf)[5], levels = levels(dd$yrf)),
                   obs_name = factor(levels(dd$obs_name)[1], levels = levels(dd$obs_name)),
                   tripf = factor(levels(dd$tripf)[1], levels = levels(dd$tripf)))
  if (withC) nd$Clusterf <- factor(levels(dd$Clusterf)[1], levels = levels(dd$Clusterf))
  exp(as.numeric(predict(mm, nd, exclude = c("s(obs_name)", "s(tripf)", "s(loglen_c,tripf)"))))
}
B <- c(ML = max(abs(100 * (pred(m1, TRUE) / pred(m0, FALSE) - 1))),
       REML = max(abs(100 * (pred(r1, TRUE) / pred(r0, FALSE) - 1))))
cat(sprintf("\n=== B: targeting cluster, max |change| in predicted weight, 90-160 cm: ML %.3f%% | REML %.3f%% (35_ quoted REML) ===\n",
            B["ML"], B["REML"]))
out$B <- B

# ---------------------------------------------------------------- C: slope split, ML
d <- fd %>% mutate(obs_name = factor(obs_name), tripf = factor(tripf),
                   sexf = factor(sexf), yrf = factor(yrf)) %>% as.data.frame()
F_OS <- "logwt ~ s(loglen, k = 20) + s(obs_name, bs = 're') + sexf +
  te(lon, lat, mon, k = c(6, 6, 4), bs = c('cr', 'cr', 'cc')) + yrf + s(tripf, bs = 're') + s(loglen_c, tripf, bs = 're') + s(loglen_c, obs_name, bs = 're')"
JOBDIR <- file.path(OUT, "random_smooth_jobs")
outf <- file.path(JOBDIR, sprintf("OS_n%d_t%d_%s_ML.rds", nrow(d), nlevels(d$tripf), substr(digest(paste(F_OS, "ML")), 1, 8)))
if (file.exists(outf)) m <- readRDS(outf) else {
  cat("\nfitting Model A + observer slope, gam(ML) ...\n"); t0 <- Sys.time()
  m <- gam(as.formula(F_OS), data = d, family = scat, method = "ML", gamma = 1.4)
  m$fit_minutes <- as.numeric(difftime(Sys.time(), t0, units = "mins")); saveRDS(m, outf)
}
C <- data.frame(model = c("A", "A + observer slope", "A + observer slope"),
                term = c("s(loglen_c,tripf)", "s(loglen_c,tripf)", "s(loglen_c,obs_name)"),
                sd_est = c(vcsd(mA, "s(loglen_c,tripf)"), vcsd(m, "s(loglen_c,tripf)"), vcsd(m, "s(loglen_c,obs_name)")))
cat(sprintf("\n=== C: slope SDs, gam ML (fit %.1f min) ===\n", m$fit_minutes)); print(C, row.names = FALSE, digits = 4)
cat(sprintf("  combined sqrt(trip^2 + observer^2) = %.4f against Model A's %.4f | observer share %.0f%% | dAIC for the observer slope %+.1f\n",
            sqrt(sum(C$sd_est[2:3]^2)), C$sd_est[1], 100 * C$sd_est[3]^2 / sum(C$sd_est[2:3]^2), AIC(m) - AIC(mA)))
out$C <- C; out$C_daic <- AIC(m) - AIC(mA)
out$engine <- "gam ML throughout; SDs are gam.vcomp estimates"
saveRDS(out, file.path(OUT, "engine_consistency.rds"))
message("87_engine_consistency.R complete")
