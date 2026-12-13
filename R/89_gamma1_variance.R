# ==============================================================================
# 89_gamma1_variance.R -- estimated SDs of the random effects at gamma = 1
#
# Sections 3.4, 4.6, and 4.9, Supplementary Text S2.2. Under REML and ML, mgcv
# applies gamma by treating the data as n/gamma observations, so gamma > 1
# penalises random effects as well as smooths and shrinks their estimated
# variances. Model A keeps gamma = 1.4 for its smooths (section 4.1); the SDs of
# its random effects are taken from the same model fitted at gamma = 1.
#
# Two Model A fits at gamma = 1, each on the data of the corresponding
# gamma = 1.4 fit, so the data are identical:
#   RGG  Model A on the RGG analysis dataset (2009-2014; the ML fit saved by 45_)
#   OS   Model A + s(loglen_c, obs_name, bs = "re") (the ML fit saved by 87_)
# together with Model A at gamma = 1 on the analysis dataset (85_). Reports the
# estimated SDs (gam.vcomp, with 95% intervals) and the SDs of the predicted
# effects at both values of gamma.
# ENGINE: gam(ML), scaled-t. TIMING: two fits in parallel, 20-40 min.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
suppressMessages({ library(digest); library(parallel) })
JOBDIR <- file.path(OUT, "gamma1_jobs"); if (!dir.exists(JOBDIR)) dir.create(JOBDIR, recursive = TRUE)
vcsd <- function(m, lab) { v <- gam.vcomp(m); v <- if (is.list(v)) v$vc else v; unname(v[lab, "std.dev"]) }
vcci <- function(m, lab) { v <- gam.vcomp(m); v <- if (is.list(v)) v$vc else v; unname(v[lab, c("lower", "upper")]) }
blsd <- function(m, lab) { labs <- vapply(m$smooth, function(z) z$label, ""); i <- match(lab, labs)
  sd(coef(m)[m$smooth[[i]]$first.para:m$smooth[[i]]$last.para]) }
pct <- function(s) 100 * (exp(s) - 1)

jobs <- list(RGG = list(src = saved_fit("rgg_jobs", "^rgg_smooth_.*_ML\\.rds$")),            # 45_
             OS  = list(src = saved_fit("random_smooth_jobs", "^OS_.*_ML\\.rds$")))         # 87_
for (k in names(jobs)) {
  mm <- readRDS(jobs[[k]]$src); stopifnot(mm$method == "ML")
  jobs[[k]]$form <- paste(deparse(formula(mm), width.cutoff = 500L), collapse = " ")
  jobs[[k]]$file <- file.path(JOBDIR, sprintf("%s_n%d_%s_g1_ML.rds", k, nrow(mm$model),
                                              substr(digest(paste(jobs[[k]]$form, "ML", 1)), 1, 8)))
  cat(sprintf("%s: gamma = 1.4 fit %s, n = %d\n  %s\n", k, basename(jobs[[k]]$src), nrow(mm$model), jobs[[k]]$form))
}
fit_g1 <- function(job) {
  if (file.exists(job$file)) return(job$file)
  .libPaths(LIB); suppressMessages(library(mgcv))
  dd <- readRDS(job$src)$model
  t0 <- Sys.time()
  m <- gam(as.formula(job$form), data = dd, family = scat, method = "ML", gamma = 1)
  m$fit_minutes <- as.numeric(difftime(Sys.time(), t0, units = "mins")); saveRDS(m, job$file); job$file
}
todo <- Filter(function(j) !file.exists(j$file), jobs)
if (length(todo)) {
  cl <- makeCluster(length(todo)); clusterExport(cl, "LIB", envir = environment()); t0 <- Sys.time()
  invisible(parLapply(cl, todo, fit_g1)); stopCluster(cl)
  cat(sprintf("fits done in %.1f min\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}

g1  <- readRDS(modelA_g1_file())                                 # 85_
g14 <- readRDS(file.path(OUT, "final_model.rds"))$m              # 32_
stopifnot(g1$method == "ML", nrow(g1$model) == nrow(g14$model))
R1  <- readRDS(jobs$RGG$file); R14 <- readRDS(jobs$RGG$src)
O1  <- readRDS(jobs$OS$file);  O14 <- readRDS(jobs$OS$src)
TT <- c(observer = "s(obs_name)", trip = "s(tripf)", trip_slope = "s(loglen_c,tripf)")
sds <- function(m, g, lab) data.frame(model = lab, gamma = g, term = names(TT),
  est = sapply(TT, function(x) vcsd(m, x)), lo = sapply(TT, function(x) vcci(m, x)[1]),
  hi = sapply(TT, function(x) vcci(m, x)[2]), pred = sapply(TT, function(x) blsd(m, x)), row.names = NULL)
A <- rbind(sds(g14, 1.4, "Model A, 2015-2022"), sds(g1, 1, "Model A, 2015-2022"),
           sds(R14, 1.4, "Model A, 2009-2014"), sds(R1, 1, "Model A, 2009-2014"))
A$est_pct <- ifelse(A$term == "trip_slope", NA, pct(A$est))
cat("\n=== estimated SDs (gam.vcomp, 95% CI) and SDs of predicted effects, gam ML ===\n")
print(A, digits = 4, row.names = FALSE)
OS <- data.frame(gamma = c(1.4, 1), trip = c(vcsd(O14, TT[3]), vcsd(O1, TT[3])),
                 observer = c(vcsd(O14, "s(loglen_c,obs_name)"), vcsd(O1, "s(loglen_c,obs_name)")),
                 daic = c(AIC(O14) - AIC(g14), AIC(O1) - AIC(g1)))
OS$trip_share_var <- OS$trip^2 / (OS$trip^2 + OS$observer^2)
cat("\n=== Model A + observer slope: trip and observer slope SDs ===\n"); print(OS, digits = 4, row.names = FALSE)
write_csv(A, file.path(OUT, "TableR136_gamma1_sds.csv"))
saveRDS(list(sd = A, obs_slope = OS,
             files = c(modelA_g1 = basename(modelA_g1_file()), rgg_g1 = basename(jobs$RGG$file), os_g1 = basename(jobs$OS$file))),
        file.path(OUT, "gamma1_vc.rds"))
message("89_gamma1_variance.R complete")
