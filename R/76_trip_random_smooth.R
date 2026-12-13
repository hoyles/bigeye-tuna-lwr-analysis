# ==============================================================================
# 76_trip_random_smooth.R
# -- does each trip need its own curve?
#
# Sections 3.4 and 4.6.2. Analysis dataset. In Model A each trip's curve is the
# common smooth shifted by the trip intercept and tilted by the trip slope. Three
# fits compare that with trip-level curvature:
#   A   Model A;
#   Q   A plus a random quadratic per trip, s(loglen_q, tripf, bs = "re");
#   FS  A with the trip intercept and slope replaced by a factor smooth,
#       s(loglen_c, tripf, bs = "fs", xt = "cr", k = 4).
# None adds an unpenalised term, so the REML scores are comparable; AIC is also
# reported.
# ENGINE: gam(REML), scaled-t, gamma = 1.4. TIMING: three fits on 3 workers,
# 20-40 min. Each fit is saved under a name that hashes its formula.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
suppressMessages({library(parallel); library(digest)})

JOBDIR <- file.path(OUT, "random_smooth_jobs")
if (!dir.exists(JOBDIR)) dir.create(JOBDIR, recursive = TRUE)

d <- readRDS(file.path(OUT, "final_dataset.rds"))$d
d <- d %>% mutate(obs_name = factor(obs_name), tripf = factor(tripf),
                  sexf = factor(sexf), yrf = factor(yrf)) %>% as.data.frame()
stopifnot(abs(mean(d$loglen_c)) < 1e-10)
d$loglen_q <- d$loglen_c^2 - mean(d$loglen_c^2)

COMMON <- "s(loglen, k = 20) + s(obs_name, bs = 're') + sexf +
  te(lon, lat, mon, k = c(6, 6, 4), bs = c('cr', 'cr', 'cc')) + yrf"
FORMS <- list(
  A  = paste("logwt ~", COMMON, "+ s(tripf, bs = 're') + s(loglen_c, tripf, bs = 're')"),
  Q  = paste("logwt ~", COMMON, "+ s(tripf, bs = 're') + s(loglen_c, tripf, bs = 're') +",
             "s(loglen_q, tripf, bs = 're')"),
  FS = paste("logwt ~", COMMON, "+ s(loglen_c, tripf, bs = 'fs', xt = 'cr', k = 4)"))

run_fit <- function(id) {
  .libPaths(LIB); suppressMessages({library(mgcv); library(digest)})
  f <- as.formula(FORMS[[id]])
  outf <- file.path(JOBDIR, sprintf("%s_n%d_t%d_%s.rds", id, nrow(d), nlevels(d$tripf),
                                    substr(digest(FORMS[[id]]), 1, 8)))
  if (file.exists(outf)) return(readRDS(outf))
  t0 <- Sys.time()
  m <- try(gam(f, data = d, family = scat, method = "REML", gamma = 1.4), silent = TRUE)
  if (inherits(m, "try-error")) return(list(id = id, error = as.character(m)))
  m$fit_minutes <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
  saveRDS(m, outf)
  m
}
cat("fitting A, Q and FS under gam(REML) on 3 workers ...\n")
cl <- makeCluster(3)
clusterExport(cl, c("d", "FORMS", "LIB", "JOBDIR"), envir = environment())
t0 <- Sys.time()
fits <- parLapplyLB(cl, names(FORMS), run_fit); stopCluster(cl)
names(fits) <- names(FORMS)
cat(sprintf("  elapsed %.1f min\n\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
for (id in names(fits)) if (!inherits(fits[[id]], "gam"))
  cat("FIT FAILED:", id, fits[[id]]$error, "\n")
ok <- names(fits)[sapply(fits, inherits, "gam")]

# --- comparison ---------------------------------------------------------------
term_edf <- function(m, pat) {
  lab <- sapply(m$smooth, function(z) z$label); i <- grep(pat, lab, fixed = TRUE)
  if (!length(i)) return(NA_real_)
  sum(sapply(i, function(j) sum(m$edf[m$smooth[[j]]$first.para:m$smooth[[j]]$last.para])))
}
cmp <- bind_rows(lapply(ok, function(id) { m <- fits[[id]]
  data.frame(model = id, minutes = round(m$fit_minutes, 1), REML = -m$gcv.ubre,
             AIC = AIC(m), dev_expl = 100 * summary(m)$dev.expl, edf_total = sum(m$edf),
             edf_len = term_edf(m, "s(loglen)"), edf_obs = term_edf(m, "s(obs_name)"),
             edf_trip_terms = term_edf(m, "tripf"), nu = m$family$getTheta(TRUE)[1]) }))
cmp$dREML <- cmp$REML - cmp$REML[cmp$model == "A"]
cmp$dAIC  <- cmp$AIC  - cmp$AIC[cmp$model == "A"]
cat("=== A against trip-level curvature (REML = restricted log-likelihood; higher is better) ===\n")
print(cmp, row.names = FALSE, digits = 6)

cat("\n=== variance components (gam.vcomp, natural scale) ===\n")
for (id in ok) { cat("--", id, "\n"); print(gam.vcomp(fits[[id]])) }

# the population curve each model delivers, observer and trip terms excluded
LENS <- 70:200                                   # every 1 cm, so a range quoted in the text is covered
SHOW <- c(70, 80, 90, 100, 110, 120, 140, 160, 180, 200)
nd <- data.frame(loglen = log(LENS), loglen_c = log(LENS) - mean(d$loglen), loglen_q = 0,
                 obs_name = levels(d$obs_name)[1], tripf = levels(d$tripf)[1],
                 sexf = factor("F", levels = levels(d$sexf)), lon = median(d$lon),
                 lat = median(d$lat), mon = 6, yrf = factor("2015", levels = levels(d$yrf)))
pred_pop <- function(m) {
  lab <- sapply(m$smooth, function(z) z$label)
  ex <- lab[grepl("obs_name|tripf", lab)]
  as.numeric(predict(m, nd, exclude = ex))
}
if ("A" %in% ok) {
  pA <- pred_pop(fits$A)
  pc <- data.frame(length = LENS)
  for (id in setdiff(ok, "A")) pc[[paste0(id, "_vs_A_pct")]] <- round(100 * (exp(pred_pop(fits[[id]]) - pA) - 1), 3)
  cat("\n=== population prediction relative to A (%), observer and trip terms excluded ===\n")
  print(pc[pc$length %in% SHOW, ], row.names = FALSE)
  write_csv(pc, file.path(OUT, "TableR123_trip_curvature_popcurve.csv"))
}
write_csv(cmp, file.path(OUT, "TableR120_trip_random_smooth.csv"))
saveRDS(list(cmp = cmp, forms = FORMS), file.path(OUT, "trip_random_smooth.rds"))
message("76_trip_random_smooth.R complete")
