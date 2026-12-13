# ==============================================================================
# 67_day_block_re.R
# -- random effects for blocks of consecutive days within a trip
#
# Supplementary Text S1.3. Analysis dataset. Each trip-day holds one set, and the
# analysis dataset one fish per set, so a day random effect is not identifiable.
# Blocks of 3, 5, or 7 consecutive days are; the script reports the block SD, the
# lag-1 residual correlation, and the cost of each fit.
# ENGINE: bam(discrete = TRUE). TIMING: one to two hours; the 3-day block is the
# slowest.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
set.seed(20260903)

d <- readRDS(file.path(OUT, "final_dataset.rds"))$d
d <- d %>% mutate(obs_name = factor(obs_name), tripf = factor(tripf),
                  sexf = factor(sexf), yrf = factor(yrf),
                  loglen_c = loglen - mean(loglen)) %>% as.data.frame()
d$dayn <- as.numeric(as.Date(d$workdate))
d <- d %>% group_by(tripf) %>% mutate(dwt = dayn - min(dayn)) %>% ungroup() %>%
  as.data.frame()

cat("=== identification check ===\n")
cat(sprintf("  %d fish | %d sets | %d trip-days | %.2f fish per trip-day\n",
            nrow(d), n_distinct(d$setf), n_distinct(paste(d$tripf, d$dayn)),
            nrow(d)/n_distinct(paste(d$tripf, d$dayn))))
cat("  One observation per trip-day: a DAY random effect is not identifiable.\n")
tl <- d %>% group_by(tripf) %>% summarise(sets = dplyr::n(), span = max(dwt)+1, .groups="drop")
cat(sprintf("  trip length: median %.0f days (IQR %.0f-%.0f), median %.0f sets\n",
            median(tl$span), quantile(tl$span,.25), quantile(tl$span,.75), median(tl$sets)))

SP <- "te(lon, lat, mon, k = c(6,6,4), bs = c('cr','cr','cc'))"
RE <- "s(obs_name, bs='re') + s(tripf, bs='re') + s(loglen_c, tripf, bs='re')"
base <- paste("logwt ~ s(loglen, k=20) +", RE, "+ sexf +", SP, "+ yrf")

edf_of <- function(m, lab) {
  L <- vapply(m$smooth, function(z) z$label, character(1))
  i <- match(lab, L); if (is.na(i)) return(NA_real_)
  sum(m$edf[m$smooth[[i]]$first.para:m$smooth[[i]]$last.para])
}
sd_of <- function(m, lab) {
  L <- vapply(m$smooth, function(z) z$label, character(1))
  i <- match(lab, L); if (is.na(i)) return(NA_real_)
  stats::sd(coef(m)[m$smooth[[i]]$first.para:m$smooth[[i]]$last.para])
}
# residual correlation between sets one day apart, trip-centred: the quantity the
# block effect exists to remove
lag1 <- function(m) {
  z <- d
  z$r <- z$logwt - as.numeric(predict(m, newdata = z))
  z <- z %>% group_by(tripf) %>% mutate(rc = r - mean(r)) %>% ungroup() %>% as.data.frame()
  v <- stats::var(z$rc); acc <- numeric(0)
  for (tp in levels(z$tripf)) {
    y <- z[z$tripf == tp, ]; if (nrow(y) < 3) next
    ij <- t(utils::combn(nrow(y), 2))
    k <- abs(y$dayn[ij[,1]] - y$dayn[ij[,2]]) == 1
    if (any(k)) acc <- c(acc, (y$rc[ij[k,1]] - mean(z$rc)) * (y$rc[ij[k,2]] - mean(z$rc)) / v)
  }
  c(corr = mean(acc), pairs = length(acc))
}

cat("\n=== fits ===\n")
t0 <- Sys.time()
m0 <- bam(as.formula(base), data = d, family = scat, method = "fREML", discrete = TRUE)
t_base <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
l0 <- lag1(m0)
cat(sprintf("  baseline                  %5.1f s | AIC %10.1f | spatial edf %5.2f | lag-1 r %+.4f\n",
            t_base, AIC(m0), edf_of(m0, "te(lon,mon,lat)"), l0["corr"]))

out <- list()
MAXLEV <- 3000   # refuse a term that made bam consume 15 GB without converging
for (K in c(7, 5, 3)) {
  z <- d
  z$blockf <- factor(paste(z$tripf, z$dwt %/% K))
  nb <- nlevels(z$blockf); per <- nrow(z)/nb
  if (nb > MAXLEV) {
    cat(sprintf("  %d-day block  n=%5d lev  SKIPPED: above MAXLEV = %d; K = 3 was
",
                K, nb, MAXLEV))
    cat("    aborted at 78 min CPU and 15 GB on 2026-09-03. Raise MAXLEV to retry.
")
    next
  }
  t0 <- Sys.time()
  mk <- bam(as.formula(paste(base, "+ s(blockf, bs='re')")), data = z,
            family = scat, method = "fREML", discrete = TRUE)
  tt <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  dd <- d; dd$blockf <- z$blockf
  zz <- lag1(mk)
  cat(sprintf("  %d-day block  n=%5d lev  %5.1f s (%.1fx) | dAIC %+8.1f | block SD %.4f | edf %6.1f | spatial edf %5.2f | lag-1 r %+.4f\n",
              K, nb, tt, tt/t_base, AIC(mk) - AIC(m0), sd_of(mk, "s(blockf)"),
              edf_of(mk, "s(blockf)"), edf_of(mk, "te(lon,mon,lat)"), zz["corr"]))
  out[[as.character(K)]] <- list(K = K, levels = nb, per_level = per, secs = tt,
                                 ratio = tt/t_base, dAIC = AIC(mk) - AIC(m0),
                                 sd = sd_of(mk, "s(blockf)"),
                                 edf = edf_of(mk, "s(blockf)"),
                                 sp_edf = edf_of(mk, "te(lon,mon,lat)"),
                                 lag1 = zz["corr"])
}
cat(sprintf("\n  baseline lag-1 residual correlation was %+.4f on %d pairs (66_: +0.094\n",
            l0["corr"], l0["pairs"]))
cat("  before centring differences). The block term is only doing its job if that\n")
cat("  figure falls. A better AIC with an unchanged correlation means the term is\n")
cat("  absorbing something else.\n")
cat("\n  COST: the ratios above are for bam(discrete=TRUE). 32_ uses gam(method=\n")
cat("  \"ML\"), which scales far worse in random-effect levels and already takes\n")
cat("  10-25 minutes. Treat the bam ratio as a lower bound.\n")

saveRDS(list(base = list(secs = t_base, aic = AIC(m0), lag1 = l0),
             blocks = out), file.path(OUT, "day_block_re.rds"))
message("67_day_block_re.R complete")
