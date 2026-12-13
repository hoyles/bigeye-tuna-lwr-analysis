# ==============================================================================
# 42_year_splithalf.R
# -- is the spatial pattern stable between years within 2015-2022?
#
# Supplementary Text S2.3. Analysis dataset. The eight years are divided into two
# halves of four years in all 35 possible ways; the spatial pattern is estimated
# separately in each half, and the cell effects of the two halves are correlated.
# The same cells and thresholds are used for splits by observer (as in 33_), so the
# year correlation can be compared with the reproducibility across observers.
# ENGINE: bam(discrete = TRUE), as 33_; only correlations are reported.
# TIMING: 140 small fits in parallel, 5-15 min.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
library(parallel)
set.seed(20260830)

CELL <- 10; MIN_FISH <- 30; MIN_OBS <- 2; NWORKER <- 16   # matched to 33_

dat <- readRDS(file.path(OUT, "final_dataset.rds"))
d <- dat$d
d$tripf <- factor(d$tripf); d$obs_name <- factor(d$obs_name); d$yrf <- factor(d$yrf)
d$cellf <- factor(paste0(floor(d$lon/CELL)*CELL, "_", floor(d$lat/CELL)*CELL))
YEARS <- levels(d$yrf)
cat(sprintf("RGT period: %d fish | years %s | %d cells at %d degrees\n",
            nrow(d), paste(range(YEARS), collapse = "-"), nlevels(d$cellf), CELL))

# Trip random slope adopted 2026-08-31 (32_): the specification these results
# are compared against must be the one the paper uses.
FORM <- logwt ~ s(loglen, k = 20) + s(obs_name, bs = "re") + s(tripf, bs = "re") +
  s(loglen_c, tripf, bs = "re") +
  sexf + cellf

run_split <- function(job) {
  .libPaths(LIB)
  suppressMessages({library(mgcv); library(dplyr); library(tibble)})
  eff <- function(dd) {
    ok <- dd %>% group_by(cellf) %>%
      summarise(f = dplyr::n(), o = n_distinct(obs_name), .groups = "drop") %>%
      filter(f >= MIN_FISH, o >= MIN_OBS) %>% pull(cellf)
    dd <- droplevels(dd[dd$cellf %in% ok, ])
    if (nlevels(dd$cellf) < 6) return(NULL)
    mm <- try(bam(FORM, data = dd, family = scat, method = "fREML",
                  discrete = TRUE, gamma = 1.4), silent = TRUE)
    if (inherits(mm, "try-error")) return(NULL)
    # prediction is at the overall mean length, so the centred value is zero
    nd <- data.frame(cellf = levels(dd$cellf), loglen = mean(d$loglen), loglen_c = 0,
                     sexf = factor("F", levels = levels(dd$sexf)),
                     obs_name = factor(levels(dd$obs_name)[1], levels = levels(dd$obs_name)),
                     tripf = factor(levels(dd$tripf)[1], levels = levels(dd$tripf)))
    ex <- intersect(c("s(obs_name)", "s(tripf)", "s(loglen_c,tripf)"),
                    vapply(mm$smooth, function(z) z$label, character(1)))
    p <- as.numeric(predict(mm, nd, exclude = ex))
    tibble(cellf = nd$cellf, est = p - mean(p))
  }
  if (job$kind == "year") {
    inA <- d$yrf %in% job$half
  } else {
    set.seed(5000 + job$id)
    h1 <- sample(levels(d$obs_name), floor(nlevels(d$obs_name)/2))
    inA <- d$obs_name %in% h1
  }
  A <- eff(d[inA, ]); B <- eff(d[!inA, ])
  if (is.null(A) || is.null(B)) return(NULL)
  j <- inner_join(A, B, by = "cellf", suffix = c("_a", "_b"))
  if (nrow(j) < 6) return(NULL)
  tibble(kind = job$kind, id = job$id, cells = nrow(j),
         contiguous = job$contiguous,
         r = cor(j$est_a, j$est_b), cov = cov(j$est_a, j$est_b))
}

# --- all 35 distinct 4/4 partitions of the eight years ------------------------
combs <- combn(YEARS, 4, simplify = FALSE)
keep <- combs[vapply(combs, function(x) YEARS[1] %in% x, logical(1))]  # drop mirror images
is_contig <- function(h) identical(sort(h), YEARS[1:4]) || identical(sort(h), YEARS[5:8])
jobs <- lapply(seq_along(keep), function(i)
  list(kind = "year", id = i, half = keep[[i]], contiguous = is_contig(keep[[i]])))
jobs <- c(jobs, lapply(seq_along(keep), function(i)
  list(kind = "observer", id = i, half = NULL, contiguous = NA)))
cat(sprintf("splits: %d year partitions + %d observer splits = %d fits\n",
            length(keep), length(keep), 2*length(jobs)))

cl <- makeCluster(NWORKER)
clusterExport(cl, c("d", "FORM", "LIB", "MIN_FISH", "MIN_OBS"), envir = environment())
t0 <- Sys.time()
res <- bind_rows(Filter(Negate(is.null), parLapplyLB(cl, jobs, run_split)))
stopCluster(cl)
cat(sprintf("elapsed %.1f min\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))

# --- results ------------------------------------------------------------------
summarise_kind <- function(k) {
  s <- res %>% filter(kind == k)
  if (!nrow(s)) return(NULL)
  tt <- t.test(s$cov)
  # independent noise contributes zero covariance, so the covariance between
  # halves estimates the variance of the component they share
  sd_consistent <- if (mean(s$cov) > 0) sqrt(mean(s$cov)) else NA_real_
  tibble(kind = k, splits = nrow(s), cells_med = median(s$cells),
         mean_r = mean(s$r), sd_r = sd(s$r), min_r = min(s$r), max_r = max(s$r),
         mean_cov = mean(s$cov), t = unname(tt$statistic), p = tt$p.value,
         consistent_sd_pct = 100*(exp(sd_consistent) - 1))
}
summ <- bind_rows(lapply(c("year", "observer"), summarise_kind))
cat("\n=== split-half consistency of the spatial pattern ===\n")
cat("    (consistent_sd_pct is the shared component, from the between-half covariance)\n")
print(as.data.frame(summ %>% mutate(across(where(is.numeric), ~round(.x, 4)))),
      row.names = FALSE)

yr <- res %>% filter(kind == "year"); ob <- res %>% filter(kind == "observer")
cat(sprintf("\n  year splits      : mean r = %+.3f (range %+.3f to %+.3f, n = %d)\n",
            mean(yr$r), min(yr$r), max(yr$r), nrow(yr)))
cat(sprintf("  observer splits  : mean r = %+.3f (range %+.3f to %+.3f, n = %d)\n",
            mean(ob$r), min(ob$r), max(ob$r), nrow(ob)))
if (nrow(yr) && nrow(ob)) {
  wt <- t.test(yr$r, ob$r)
  cat(sprintf("  difference       : %+.3f, p = %s\n",
              mean(yr$r) - mean(ob$r), format.pval(wt$p.value, digits = 2)))
}
ct <- yr %>% filter(contiguous); iv <- yr %>% filter(!contiguous)
if (nrow(ct)) cat(sprintf("\n  contiguous splits (early vs late): mean r = %+.3f (n = %d)\n",
                          mean(ct$r), nrow(ct)))
if (nrow(iv)) cat(sprintf("  interleaved splits               : mean r = %+.3f (n = %d)\n",
                          mean(iv$r), nrow(iv)))
cat("  If contiguous is much lower than interleaved, the pattern is DRIFTING;\n")
cat("  if the two are similar, any instability is year-to-year noise.\n")

cat("\n=== consistency of each kind of split ===\n")
if (nrow(yr) && nrow(ob)) {
  py <- t.test(yr$cov)$p.value; po <- t.test(ob$cov)$p.value
  pd <- t.test(yr$r, ob$r)$p.value
  cat(sprintf("  observer splits: mean covariance of cell effects against zero, p = %s\n",
              format.pval(po, digits = 2)))
  cat(sprintf("  year splits    : mean covariance of cell effects against zero, p = %s\n",
              format.pval(py, digits = 2)))
  cat(sprintf("  difference     : %+.3f in mean r, p = %s\n",
              mean(yr$r) - mean(ob$r), format.pval(pd, digits = 2)))
  # The comparison is the difference between the two kinds of split, not whether
  # each is separately significant.
  cat("\n  CAVEAT, applies to both kinds: the splits are overlapping partitions of\n")
  cat("  the same years and the same observers, so they are not independent and the\n")
  cat("  t-tests overstate their own precision. Treat the p-values as indicative.\n")
  cat("  CAVEAT: only one of the 35 year partitions is contiguous (2015-18 vs\n")
  cat("  2019-22), because halves are enumerated to contain the first year. The\n")
  cat("  contiguous-vs-interleaved contrast above therefore rests on n = 1 and\n")
  cat("  cannot separate drift from year-to-year noise.\n")
}

write_csv(res,  file.path(OUT, "TableR67_year_splithalf_raw.csv"))
write_csv(summ, file.path(OUT, "TableR68_year_vs_observer_splithalf.csv"))
saveRDS(list(res = res, summ = summ), file.path(OUT, "year_splithalf.rds"))
message("42_year_splithalf.R complete")
