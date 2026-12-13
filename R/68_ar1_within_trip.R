# ==============================================================================
# 68_ar1_within_trip.R
# -- AR1 residuals within trips
#
# Supplementary Text S1.3. Analysis dataset. Whether bam's AR1 residual model is
# available with scaled-t errors, and, with Gaussian errors, whether modelling AR1
# correlation at gamma = 1 gives the effective degrees of freedom that gamma = 1.4
# gives without it. A diagnostic only; Model A is not changed.
# ENGINE: bam(discrete = TRUE). TIMING: 1-3 min.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
set.seed(20260903)

d <- readRDS(file.path(OUT, "final_dataset.rds"))$d
d <- d %>% mutate(obs_name = factor(obs_name), tripf = factor(tripf),
                  sexf = factor(sexf), yrf = factor(yrf),
                  loglen_c = loglen - mean(loglen)) %>% as.data.frame()
d$dayn <- as.numeric(as.Date(d$workdate))

# AR1 in bam is defined on DATAFRAME ORDER, so the data must be sorted by trip
# and then by day, and AR.start must flag the first row of each trip so the
# correlation is not carried across trip boundaries.
d <- d[order(d$tripf, d$dayn), ]
d$ARstart <- !duplicated(d$tripf)
cat(sprintf("%d rows sorted by trip and day | %d trip starts flagged\n",
            nrow(d), sum(d$ARstart)))

SP <- "te(lon, lat, mon, k = c(6,6,4), bs = c('cr','cr','cc'))"
RE <- "s(obs_name, bs='re') + s(tripf, bs='re') + s(loglen_c, tripf, bs='re')"
form <- as.formula(paste("logwt ~ s(loglen, k=20) +", RE, "+ sexf +", SP, "+ yrf"))

edf_of <- function(m, lab) {
  L <- vapply(m$smooth, function(z) z$label, character(1))
  i <- match(lab, L); if (is.na(i)) return(NA_real_)
  sum(m$edf[m$smooth[[i]]$first.para:m$smooth[[i]]$last.para])
}

# ------------------------------------------------------------------------------
# 1. estimate rho from the adopted model's own residuals
# ------------------------------------------------------------------------------
fm <- readRDS(file.path(OUT, "final_model.rds"))
d$r <- as.numeric(d$logwt - as.numeric(predict(fm$m, newdata = d)))
lag1 <- unlist(lapply(split(d, d$tripf), function(z) {
  if (nrow(z) < 3) return(numeric(0))
  z <- z[order(z$dayn), ]
  k <- diff(z$dayn) == 1
  if (!any(k)) return(numeric(0))
  data.frame(a = z$r[-nrow(z)][k], b = z$r[-1][k])
}), use.names = FALSE)
pr <- do.call(rbind, lapply(split(d, d$tripf), function(z) {
  if (nrow(z) < 3) return(NULL)
  z <- z[order(z$dayn), ]; k <- diff(z$dayn) == 1
  if (!any(k)) return(NULL)
  data.frame(a = z$r[-nrow(z)][k], b = z$r[-1][k])
}))
RHO <- stats::cor(pr$a, pr$b)
cat(sprintf("empirical lag-1 residual autocorrelation within trip: %.4f (%d consecutive pairs)\n\n",
            RHO, nrow(pr)))

# ------------------------------------------------------------------------------
# 2. is rho available under the adopted family?
# ------------------------------------------------------------------------------
cat("=== does bam accept an AR1 term with scaled-t errors? ===\n")
tt <- try(suppressWarnings(bam(form, data = d, family = scat, method = "fREML",
                               discrete = TRUE, rho = RHO, AR.start = d$ARstart)),
          silent = TRUE)
if (inherits(tt, "try-error")) {
  cat("  NO. bam refused:\n")
  cat(sprintf("    %s\n", trimws(strsplit(as.character(tt), "\n")[[1]][1])))
  scat_ok <- FALSE
} else {
  cat("  It ran without error. Check whether rho was actually USED, not ignored:\n")
  m_no <- bam(form, data = d, family = scat, method = "fREML", discrete = TRUE)
  same <- isTRUE(all.equal(AIC(tt), AIC(m_no), tolerance = 1e-8))
  cat(sprintf("    AIC with rho %.2f vs without %.2f -> %s\n", AIC(tt), AIC(m_no),
              if (same) "IDENTICAL: rho was silently ignored" else "different: rho was applied"))
  scat_ok <- !same
}

# ------------------------------------------------------------------------------
# 3. Gaussian 2x2: does AR1 do the job gamma is doing?
# ------------------------------------------------------------------------------
cat("\n=== Gaussian diagnostic: AR1 (off/on) x gamma (1.0/1.4) ===\n")
cat("   (a model the paper does NOT adopt; this explains gamma, it cannot license\n")
cat("    a change of specification)\n")
res <- list(); i <- 0
for (g in c(1.0, 1.4)) for (ar in c(FALSE, TRUE)) {
  t0 <- Sys.time()
  m <- if (ar) bam(form, data = d, family = gaussian(), method = "fREML",
                   discrete = TRUE, gamma = g, rho = RHO, AR.start = d$ARstart)
       else    bam(form, data = d, family = gaussian(), method = "fREML",
                   discrete = TRUE, gamma = g)
  i <- i + 1
  res[[i]] <- data.frame(gamma = g, AR1 = ar,
                         secs = round(as.numeric(difftime(Sys.time(), t0, units="secs")), 1),
                         edf_total = round(sum(m$edf), 1),
                         edf_spatial = round(edf_of(m, "te(lon,mon,lat)"), 2),
                         edf_length  = round(edf_of(m, "s(loglen)"), 2))
}
R <- bind_rows(res)
print(as.data.frame(R), row.names = FALSE)

a <- R[R$gamma == 1.0 & !R$AR1, ]; b <- R[R$gamma == 1.4 & !R$AR1, ]
cc <- R[R$gamma == 1.0 &  R$AR1, ]
cat(sprintf("\n  gamma alone (1.0 -> 1.4, no AR1): spatial edf %.2f -> %.2f\n",
            a$edf_spatial, b$edf_spatial))
cat(sprintf("  AR1 alone (at gamma = 1.0):        spatial edf %.2f -> %.2f\n",
            a$edf_spatial, cc$edf_spatial))
cat("  If AR1 at gamma = 1 moves the spatial edf about as far as gamma = 1.4 does,\n")
cat("  then gamma was standing in for the temporal correlation. If AR1 barely\n")
cat("  moves it, gamma is doing something else and the account in section 3.4\n")
cat("  needs revisiting again.\n")
cat(sprintf("\n  COST: AR1 fits took %.1f s against %.1f s without, versus 78 MINUTES\n",
            mean(R$secs[R$AR1]), mean(R$secs[!R$AR1])))
cat("  and 15 GB for the 3-day block random effect in 67_. AR1 adds one parameter\n")
cat("  and a residual transformation; a random effect adds thousands of levels.\n")

write_csv(R, file.path(OUT, "TableR102_ar1_diagnostic.csv"))
saveRDS(list(rho = RHO, pairs = nrow(pr), scat_ok = scat_ok, grid = R),
        file.path(OUT, "ar1_within_trip.rds"))
message("68_ar1_within_trip.R complete")
