# ==============================================================================
# 83_cv_spatial_k.R
# -- the spatial basis dimension on withheld trips
#
# Sections 3.2 and 4.1. Analysis dataset. Model A with k = (6, 6, 4) for
# te(lon, lat, mon) against Model A with k = (10, 10, 4), on the folds of 81_,
# scored by the full predictive log score (observer, trip, and slope variance
# added back). The Model A fits are read from 81_'s saved folds.
# ENGINE: bam(discrete = TRUE); only fold differences are reported.
# TIMING: 10 fits on 6 workers, about 3 min.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
suppressMessages(library(parallel))
JOBDIR <- file.path(OUT, "table5_cv_jobs")   # 81_'s folds
fd <- readRDS(file.path(OUT, "final_dataset.rds")); d <- fd$d
d <- d %>% mutate(obs_name = factor(obs_name), tripf = factor(tripf), sexf = factor(sexf), yrf = factor(yrf)) %>% as.data.frame()

sp_of <- function(k) sprintf("te(lon, lat, mon, k = c(%s), bs = c('cr','cr','cc'))", k)
moda  <- function(k) paste("logwt ~ s(loglen, k = 20) + s(obs_name, bs = 're') + sexf +", sp_of(k),
                           "+ yrf + s(tripf, bs = 're') + s(loglen_c, tripf, bs = 're')")
SPECS <- list(modA = moda("6,6,4"), modA_k10 = moda("10,10,4"))

set.seed(20260831)                                    # the fold assignment of 61_, 78_ and 81_
K <- 10; trips <- levels(d$tripf)
fold <- setNames(sample(rep(1:K, length.out = length(trips))), trips)
d$fold <- fold[as.character(d$tripf)]

cv_job <- function(j) {                               # as 81_
  .libPaths(LIB); suppressMessages(library(mgcv))
  key <- substr(digest::digest(S[[j$spec]]), 1, 8)
  outf <- file.path(JOBDIR, if (j$spec == "modA") sprintf("cv_modA_%d.rds", j$k) else sprintf("cv_%s_%s_%d.rds", j$spec, key, j$k))
  if (file.exists(outf)) return(readRDS(outf))
  tr <- droplevels(D[D$fold != j$k, ]); te <- D[D$fold == j$k, ]
  te <- te[te$obs_name %in% levels(tr$obs_name) & te$yrf %in% levels(tr$yrf), ]
  for (v in c("obs_name", "yrf", "sexf")) te[[v]] <- factor(te[[v]], levels = levels(tr[[v]]))
  te$tripf <- factor(levels(tr$tripf)[1], levels = levels(tr$tripf))
  m <- try(bam(as.formula(S[[j$spec]]), data = tr, family = scat, method = "fREML", discrete = TRUE, gamma = 1.4), silent = TRUE)
  if (inherits(m, "try-error")) return(NULL)
  labs <- vapply(m$smooth, function(z) z$label, character(1))
  ex <- intersect(c("s(obs_name)", "s(tripf)", "s(loglen_c,tripf)"), labs)
  p <- as.numeric(predict(m, newdata = te, exclude = ex, discrete = FALSE))
  th <- m$family$getTheta(TRUE); nu <- th[1]; sig <- th[2]
  gv <- function(lab) { i <- match(lab, labs); if (is.na(i)) 0 else var(coef(m)[m$smooth[[i]]$first.para:m$smooth[[i]]$last.para]) }
  vt <- sig^2 * nu / (nu - 2) + gv("s(obs_name)") + gv("s(tripf)") + gv("s(loglen_c,tripf)") * te$loglen_c^2
  ie <- grep("te(", labs, fixed = TRUE)
  r <- data.frame(spec = j$spec, fold = j$k, n = nrow(te),
                  logscore_full = mean(dnorm(te$logwt, p, sqrt(vt), log = TRUE)), rmse = sqrt(mean((te$logwt - p)^2)),
                  edf_sp = sum(m$edf[m$smooth[[ie]]$first.para:m$smooth[[ie]]$last.para]))
  saveRDS(r, outf); r
}
# 81_'s cached Model A folds carry no edf_sp; add it as NA
jobs <- unlist(lapply(names(SPECS), function(s) lapply(1:K, function(k) list(spec = s, k = k))), recursive = FALSE)
cl <- makeCluster(6); clusterEvalQ(cl, library(digest))
clusterExport(cl, c("LIB", "JOBDIR"), envir = environment()); clusterExport(cl, c("D", "S"), envir = list2env(list(D = d, S = SPECS)))
t0 <- Sys.time(); cv <- bind_rows(Filter(Negate(is.null), parLapplyLB(cl, jobs, cv_job))); stopCluster(cl)
cat(sprintf("elapsed %.1f min\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))

w <- reshape(cv[, c("fold", "spec", "logscore_full")], idvar = "fold", timevar = "spec", direction = "wide")
x <- w$logscore_full.modA - w$logscore_full.modA_k10            # positive favours k = (6, 6, 4)
res <- data.frame(base = "modA_k10", candidate = "modA (k = 6,6,4)", folds = sum(!is.na(x)), improved = sum(x > 0, na.rm = TRUE),
                  mean_gain = mean(x, na.rm = TRUE), p_paired_t = t.test(x)$p.value,
                  edf_sp_k10 = mean(cv$edf_sp[cv$spec == "modA_k10"]))
print(res, row.names = FALSE, digits = 4)
write_csv(res, file.path(OUT, "TableR132_spatial_k_cv_modelA.csv"))
saveRDS(list(cv = cv, res = res), file.path(OUT, "cv_spatial_k.rds"))
message("83_cv_spatial_k.R complete")
