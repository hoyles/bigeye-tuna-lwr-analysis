# ==============================================================================
# 65_residual_correlation.R
# -- residual correlation after Model A, and a length-by-year test
#
# Section 4.4 and Supplementary Text S4. Analysis dataset. Residual correlation
# within trips, between nearby cells, between nearby months, and along the length
# axis. A maturation signal stays at the same length every year, whereas a cohort
# signal moves to greater lengths in later years; the year-by-length residual
# surface is correlated with itself one year apart to tell the two apart. A
# length-by-year interaction is also tested on withheld trips.
# ENGINE: bam(discrete = TRUE), gamma = 1.4, for the refits; only differences and
# correlations are reported. TIMING: 10-20 min.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
set.seed(20260903)
CELL <- 5; MIN_SETS <- 10; LBIN <- 10; MIN_N <- 20

fm <- readRDS(file.path(OUT, "final_model.rds")); m <- fm$m
d  <- readRDS(file.path(OUT, "final_dataset.rds"))$d
d <- d %>% mutate(obs_name = factor(obs_name), tripf = factor(tripf),
                  sexf = factor(sexf), yrf = factor(yrf),
                  loglen_c = loglen - mean(loglen)) %>% as.data.frame()

# Residuals AFTER everything the model contains, random effects included: this is
# what is left unexplained, and what REML should be seeing as independent noise.
d$r <- as.numeric(d$logwt - as.numeric(predict(m, newdata = d)))
cat(sprintf("n = %d | residual SD %.4f (log scale)\n\n", nrow(d), sd(d$r)))

icc <- function(x, g) {
  g <- factor(g)
  gm <- tapply(x, g, mean); n <- tapply(x, g, length)
  keep <- n >= 2
  vb <- stats::var(gm[keep]); vt <- stats::var(x)
  c(icc = as.numeric(vb / vt), groups = sum(keep))
}
# ------------------------------------------------------------------------------
# (a) within trip and observer, after the random effects
# ------------------------------------------------------------------------------
cat("=== (a) residual clustering AFTER the random effects ===\n")
for (nm in c("tripf", "obs_name")) {
  z <- icc(d$r, d[[nm]])
  cat(sprintf("  %-9s ICC of residuals %+.4f over %d groups\n", nm, z["icc"], z["groups"]))
}

# ------------------------------------------------------------------------------
# (b) space: correlogram on cell-mean residuals
# ------------------------------------------------------------------------------
d$clon <- floor(lon360(d$lon)/CELL)*CELL + CELL/2
d$clat <- floor(d$lat/CELL)*CELL + CELL/2
cm <- d %>% group_by(clon, clat) %>%
  summarise(r = mean(r), n = dplyr::n(), sets = n_distinct(setf), .groups = "drop") %>%
  filter(sets >= MIN_SETS)
cat(sprintf("\n=== (b) spatial correlogram (%d cells, >= %d sets) ===\n", nrow(cm), MIN_SETS))
gcd <- function(lon1, lat1, lon2, lat2) {
  p <- pi/180
  6371 * acos(pmin(1, pmax(-1, sin(lat1*p)*sin(lat2*p) +
                             cos(lat1*p)*cos(lat2*p)*cos((lon2-lon1)*p))))
}
ij <- t(combn(nrow(cm), 2))
dist <- gcd(cm$clon[ij[,1]], cm$clat[ij[,1]], cm$clon[ij[,2]], cm$clat[ij[,2]])
prod <- (cm$r[ij[,1]] - mean(cm$r)) * (cm$r[ij[,2]] - mean(cm$r)) / stats::var(cm$r)
br <- c(0, 500, 1000, 2000, 3000, 5000, 8000, 20000)
sp <- tibble(dist, prod) %>% mutate(b = cut(dist, br)) %>% group_by(b) %>%
  summarise(pairs = dplyr::n(), corr = mean(prod), .groups = "drop")
print(as.data.frame(sp %>% mutate(corr = round(corr, 4))), row.names = FALSE)
cat("  Positive values in the near bins mean residual spatial autocorrelation the\n")
cat("  spatial surface has not absorbed. That would favour over-fitting it.\n")

# ------------------------------------------------------------------------------
# (c) time: monthly mean residuals by lag
# ------------------------------------------------------------------------------
tm <- d %>% mutate(ym = as.integer(yrf)*12 + mon) %>% group_by(ym) %>%
  summarise(r = mean(r), n = dplyr::n(), .groups = "drop") %>%
  filter(n >= MIN_N) %>% arrange(ym)
cat(sprintf("\n=== (c) temporal autocorrelation (%d month-blocks) ===\n", nrow(tm)))
if (nrow(tm) > 12) {
  a <- stats::acf(tm$r, lag.max = 6, plot = FALSE)
  cat(sprintf("  lag %d: %+.3f\n", 1:6, as.numeric(a$acf)[2:7]))
  cat(sprintf("  approx 95%% bound +/- %.3f\n", 1.96/sqrt(nrow(tm))))
} else cat("  too few month-blocks\n")

# ------------------------------------------------------------------------------
# (d) THE COHORT SCAN
# ------------------------------------------------------------------------------
d$lbin <- floor(d$length/LBIN)*LBIN + LBIN/2
d$yr   <- as.integer(as.character(d$yrf))
grid <- d %>% group_by(yr, lbin) %>%
  summarise(r = mean(r), n = dplyr::n(), .groups = "drop") %>% filter(n >= MIN_N)
cat(sprintf("\n=== (d) cohort scan (%d year x %d-cm cells with n >= %d) ===\n",
            nrow(grid), LBIN, MIN_N))
scan_off <- function(off) {
  a <- grid %>% mutate(yr2 = yr + 1, lbin2 = lbin + off) %>%
    select(yr2, lbin2, r1 = r)
  b <- grid %>% select(yr2 = yr, lbin2 = lbin, r2 = r)
  j <- inner_join(a, b, by = c("yr2", "lbin2"))
  if (nrow(j) < 8) return(c(NA, nrow(j)))
  c(suppressWarnings(stats::cor(j$r1, j$r2)), nrow(j))
}
offs <- seq(0, 30, by = LBIN)
sc <- t(vapply(offs, scan_off, numeric(2)))
res <- tibble(offset_cm = offs, corr = sc[,1], pairs = sc[,2])
print(as.data.frame(res %>% mutate(corr = round(corr, 3))), row.names = FALSE)
cat("  offset 0 = same length one year later (a fixed-length, maturation-like\n")
cat("  signal). A peak at 10-25 cm instead would indicate a cohort moving up the\n")
cat("  length axis, which is the pattern that could contaminate the length smooth.\n")

# ------------------------------------------------------------------------------
# (e) confirmatory: does the length curve's SHAPE vary by year?
# ------------------------------------------------------------------------------
SP <- "te(lon, lat, mon, k = c(6,6,4), bs = c('cr','cr','cc'))"
RE <- "s(obs_name, bs='re') + s(tripf, bs='re') + s(loglen_c, tripf, bs='re')"
base <- paste("logwt ~ s(loglen, k=20) +", RE, "+ sexf +", SP, "+ yrf")
cat("\n=== (e) does the length curve change shape between years? ===\n")
t0 <- Sys.time()
m0 <- bam(as.formula(base), data = d, family = scat, method = "fREML", discrete = TRUE, gamma = 1.4)
m1 <- bam(as.formula(paste(base, "+ ti(loglen, yr, k = c(10, 5))")), data = d,
          family = scat, method = "fREML", discrete = TRUE, gamma = 1.4)
lab <- vapply(m1$smooth, function(z) z$label, character(1))
cat(sprintf("  smooth labels: %s\n", paste(lab, collapse=" | ")))
i <- grep("loglen", lab, fixed = TRUE); i <- i[grepl("yr", lab[i], fixed = TRUE)]
edf <- if (length(i)) sum(m1$edf[m1$smooth[[i[1]]]$first.para:m1$smooth[[i[1]]]$last.para]) else NA
cat(sprintf("  ti(loglen, yr) edf %.2f | dAIC %+.1f\n", edf, AIC(m1) - AIC(m0)))

# ---- does it predict withheld trips better? ----
# Scored on the full predictive scale, adding back the observer, trip, and slope
# variance that an unseen trip requires (section 3.5).
cat("\n  trip-blocked CV, 10 folds, full predictive score:\n")
set.seed(20260903)
if (!"fold" %in% names(d)) {
  tf <- levels(d$tripf); d$fold <- match(as.character(d$tripf), tf) %% 10 + 1
}
sc <- function(form, tr, te) {
  mm <- try(bam(form, data = tr, family = scat, method = "fREML", discrete = TRUE, gamma = 1.4), silent = TRUE)
  if (inherits(mm, "try-error")) return(NA_real_)
  L <- vapply(mm$smooth, function(z) z$label, character(1))
  ex <- intersect(c("s(obs_name)", "s(tripf)", "s(loglen_c,tripf)"), L)
  pr <- predict(mm, te, se.fit = TRUE, exclude = ex)
  mu <- as.numeric(pr$fit); se <- as.numeric(pr$se.fit)
  th <- mm$family$getTheta(TRUE)
  bs <- function(l) { k <- match(l, L); if (is.na(k)) return(0)
    stats::sd(coef(mm)[mm$smooth[[k]]$first.para:mm$smooth[[k]]$last.para]) }
  v <- bs("s(obs_name)")^2 + bs("s(tripf)")^2 + bs("s(loglen_c,tripf)")^2 * te$loglen_c^2
  s2 <- sqrt(th[2]^2 + se^2 + v)
  mean(dt((te$logwt - mu)/s2, df = th[1], log = TRUE) - log(s2))
}
F0 <- as.formula(base); F1 <- as.formula(paste(base, "+ ti(loglen, yr, k = c(10, 5))"))
dd <- numeric(0)
for (k in 1:10) {
  tr <- d[d$fold != k, ]; te <- d[d$fold == k, ]
  tr$obs_name <- factor(tr$obs_name); tr$tripf <- factor(tr$tripf); tr$yrf <- factor(as.character(tr$yrf))
  te$yrf <- factor(as.character(te$yrf), levels = levels(tr$yrf))
  te <- te[!is.na(te$yrf), , drop = FALSE]; if (nrow(te) < 5) next
  te$obs_name <- factor(levels(tr$obs_name)[1], levels = levels(tr$obs_name))
  te$tripf    <- factor(levels(tr$tripf)[1],    levels = levels(tr$tripf))
  a <- sc(F1, tr, te); b <- sc(F0, tr, te)
  if (is.finite(a) && is.finite(b)) dd <- c(dd, a - b)
}
cat(sprintf("  interaction wins %d of %d folds | mean diff %+.5f | paired p = %.3f\n",
            sum(dd > 0), length(dd), mean(dd),
            if (length(dd) > 2) t.test(dd)$p.value else NA_real_))

saveRDS(list(spatial = sp, temporal = if (nrow(tm) > 12) tm else NULL,
             cohort = res, grid = grid,
             ti_edf = edf, ti_daic = AIC(m1) - AIC(m0), ti_cv = dd),
        file.path(OUT, "residual_correlation.rds"))
write_csv(res, file.path(OUT, "TableR97_cohort_scan.csv"))
write_csv(sp,  file.path(OUT, "TableR98_spatial_correlogram.csv"))
message("65_residual_correlation.R complete")
