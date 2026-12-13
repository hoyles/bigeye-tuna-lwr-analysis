# ==============================================================================
# 93_reml_gamma1.R
# -- REML against ML for Model A at gamma = 1
#
# Section 3.4. Analysis dataset. Model A refitted by gam(REML) at gamma = 1 on the
# data of 85_'s gamma = 1 ML fit, and compared with it: the estimated observer,
# trip, and trip-slope SDs, and predicted weight at 70-200 cm with random effects
# excluded.
# ENGINE: gam(REML) against gam(ML). TIMING: one fit, serial, 25-45 min.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
suppressMessages(library(digest))
JOBDIR <- file.path(OUT, "gamma1_jobs"); dir.create(JOBDIR, showWarnings = FALSE)
vcsd <- function(m, lab) { v <- gam.vcomp(m); v <- if (is.list(v)) v$vc else v; unname(v[lab, "std.dev"]) }

mML <- readRDS(modelA_g1_file())   # 85_
stopifnot(mML$method == "ML")
form <- paste(deparse(formula(mML), width.cutoff = 500L), collapse = " ")
f <- file.path(JOBDIR, sprintf("modelA_n%d_%s_g1_REML.rds", nrow(mML$model), substr(digest(paste(form, "REML", 1)), 1, 8)))
cat("formula:", form, "\n")
if (file.exists(f)) mR <- readRDS(f) else {
  t0 <- Sys.time()
  mR <- gam(as.formula(form), data = mML$model, family = scat, method = "REML", gamma = 1)
  mR$fit_minutes <- as.numeric(difftime(Sys.time(), t0, units = "mins")); saveRDS(mR, f)
}
cat(sprintf("REML fit: %.1f min\n", mR$fit_minutes))

TT <- c(observer = "s(obs_name)", trip = "s(tripf)", trip_slope = "s(loglen_c,tripf)")
sd_tab <- data.frame(term = names(TT), ML = sapply(TT, function(x) vcsd(mML, x)), REML = sapply(TT, function(x) vcsd(mR, x)))
sd_tab$pct_change <- 100 * (sd_tab$REML / sd_tab$ML - 1)
d <- readRDS(file.path(OUT, "final_dataset.rds"))$d
L <- seq(70, 200, 5)
nd <- data.frame(loglen = log(L), loglen_c = log(L) - mean(d$loglen), lat = median(d$lat), lon = median(d$lon), mon = 6,
                 yrf = factor(levels(d$yrf)[5], levels = levels(d$yrf)), sexf = factor("F", levels = levels(d$sexf)),
                 obs_name = factor(levels(d$obs_name)[1], levels = levels(d$obs_name)),
                 tripf = factor(levels(d$tripf)[1], levels = levels(d$tripf)))
ex <- unname(TT)
pdiff <- 100 * (exp(predict(mR, nd, exclude = ex) - predict(mML, nd, exclude = ex)) - 1)
cat("\n=== Model A at gamma = 1: REML against ML ===\n"); print(sd_tab, digits = 4, row.names = FALSE)
cat(sprintf("largest |change| in an SD: %.2f%% | largest |change| in predicted weight, 70-200 cm: %.3f%%\n",
            max(abs(sd_tab$pct_change)), max(abs(pdiff))))
saveRDS(list(sd = sd_tab, max_sd_change = max(abs(sd_tab$pct_change)), max_pred_change = max(abs(pdiff)),
             pred_change = data.frame(length_cm = L, pct = as.numeric(pdiff)), reml_file = basename(f)),
        file.path(OUT, "reml_vs_ml_gamma1.rds"))
message("93_reml_gamma1.R complete")
