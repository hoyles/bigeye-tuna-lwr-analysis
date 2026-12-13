# ==============================================================================
# 53_rounding_vs_seastate.R
# -- does sea state change the proportion of rounded measurements?
#
# Section 4.6.4 and Supplementary Figure S2. Retained dataset (every retained
# fish). Whether the proportion of weights, and of lengths, on a multiple of 5
# rises with wave scale, in binomial models with observer and trip random effects.
# Significance is from permuting wave scale within trips.
# ENGINE: bam(discrete = TRUE), binomial. TIMING: two fits plus 2 x 200
# permutations on 6 workers, about 10 min.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
library(parallel)
set.seed(20260830)

JOBDIR <- file.path(OUT, "rounding_jobs")
if (!dir.exists(JOBDIR)) dir.create(JOBDIR, recursive = TRUE)
NPERM <- 200; NWORKER <- 6

DROP <- readRDS(file.path(OUT, "final_dataset.rds"))$DROP
d <- da2 %>%
  filter(processtype == "RGT", year >= 2015, year <= 2022, sex %in% c("F", "M"),
         length >= 70, length <= 200, hbf > 10, !obs_name %in% DROP,
         !is.na(wavescale), !is.na(weather)) %>%
  mutate(wt5  = as.integer(weight %% 5 == 0),
         len5 = as.integer(length %% 5 == 0),
         loglen = log(length), lon = lon360(lon),
         obs_name = factor(obs_name), tripf = factor(tripID),
         yrf = factor(year), wavef = factor(wavescale),
         weatherf = factor(weather)) %>%
  droplevels() %>% as.data.frame()
cat(sprintf("ALL retained RGT fish: %d (the one-per-set set holds 14,570)\n", nrow(d)))
cat(sprintf("  %d trips | %d observers | weights on a multiple of 5: %.1f%% | lengths: %.1f%%\n",
            nlevels(d$tripf), nlevels(d$obs_name), 100*mean(d$wt5), 100*mean(d$len5)))
cat("\nraw rates by wave scale (unadjusted; observer dominates rounding, so read on):\n")
print(as.data.frame(d %>% group_by(wavef) %>%
  summarise(n = dplyr::n(), wt5 = 100*mean(wt5), len5 = 100*mean(len5),
            trips = n_distinct(tripf), .groups = "drop") %>%
  mutate(across(where(is.numeric), ~round(.x, 2)))), row.names = FALSE)

# sanity: is the sea-state contrast within trips, so trip does not absorb it?
pt <- d %>% group_by(tripf) %>% summarise(k = n_distinct(wavef), .groups = "drop")
cat(sprintf("\ndistinct wave-scale values per trip: median %d, mean %.2f (contrast is within-trip)\n",
            median(pt$k), mean(pt$k)))

F_OF <- function(y) as.formula(paste(
  y, "~ wavef + weatherf + s(loglen, k = 10) + yrf +",
  "s(obs_name, bs='re') + s(tripf, bs='re')"))

fit_one <- function(dat, y) bam(F_OF(y), data = dat, family = binomial,
                                method = "fREML", discrete = TRUE)

KEY <- script_key("53_rounding_vs_seastate.R", nrow(d))   # cache key: this code and these data
OBSF <- file.path(JOBDIR, paste0("observed_", KEY, ".rds"))
if (file.exists(OBSF)) { obs <- readRDS(OBSF); cat("\n  (observed fits cached)\n") } else {
  obs <- list()
  for (y in c("wt5", "len5")) {
    cat(sprintf("\nfitting %s ...\n", y)); t0 <- Sys.time()
    m <- fit_one(d, y)
    cat(sprintf("  %.2f min\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
    s <- summary(m)
    obs[[y]] <- list(ptab = s$p.table,
                     wave = coef(m)[grep("^wavef", names(coef(m)))],
                     sd_obs = sd(coef(m)[m$smooth[[match("s(obs_name)",
                       vapply(m$smooth, function(z) z$label, character(1)))]]$first.para:
                       m$smooth[[match("s(obs_name)",
                       vapply(m$smooth, function(z) z$label, character(1)))]]$last.para]))
  }
  saveRDS(obs, OBSF)
}

p0 <- c(wt5 = mean(d$wt5), len5 = mean(d$len5))
show <- function(y, lab) {
  cf <- obs[[y]]$ptab[grep("^wavef", rownames(obs[[y]]$ptab)), , drop = FALSE]
  cat(sprintf("\n=== %s: rounding by sea state, observer and trip modelled ===\n", lab))
  base <- qlogis(p0[[y]])
  for (i in seq_len(nrow(cf)))
    cat(sprintf("  %-9s %+7.4f logit -> %+5.2f percentage points   p = %.4g\n",
                rownames(cf)[i], cf[i,1],
                100*(plogis(base + cf[i,1]) - plogis(base)), cf[i,4]))
  cat(sprintf("  observer SD on the logit scale: %.3f\n", obs[[y]]$sd_obs))
}
show("wt5",  "WEIGHT rounding")
show("len5", "LENGTH rounding")

# ------------------------------------------------------------------------------
# permutation null: shuffle wave scale within trips
# ------------------------------------------------------------------------------
one_perm <- function(job) {
  .libPaths(LIB); suppressMessages({library(mgcv); library(dplyr)})
  set.seed(job$seed)
  dd <- D
  dd$wavef <- ave(as.character(dd$wavef), dd$tripf, FUN = function(z) sample(z))
  dd$wavef <- factor(dd$wavef, levels = levels(D$wavef))
  m <- try(bam(FF(job$y), data = dd, family = binomial,
               method = "fREML", discrete = TRUE), silent = TRUE)
  if (inherits(m, "try-error")) return(NULL)
  cf <- coef(m)[grep("^wavef", names(coef(m)))]
  data.frame(y = job$y, rep = job$rep, stat = max(abs(cf)))
}
PF <- file.path(JOBDIR, paste0("perm_", KEY, ".rds"))
if (file.exists(PF)) { perm <- readRDS(PF); cat("\n  (permutations cached)\n") } else {
  jobs <- unlist(lapply(c("wt5", "len5"), function(y)
    lapply(1:NPERM, function(i) list(y = y, rep = i,
                                     seed = ifelse(y == "wt5", 7000, 8000) + i))),
    recursive = FALSE)
  cat(sprintf("\npermuting sea state within trips: %d refits on %d workers ...\n",
              length(jobs), NWORKER))
  cl <- makeCluster(NWORKER)
  clusterExport(cl, c("D", "FF", "LIB"),
                envir = list2env(list(D = d, FF = F_OF, LIB = LIB)))
  t0 <- Sys.time()
  perm <- bind_rows(Filter(Negate(is.null), parLapplyLB(cl, jobs, one_perm)))
  stopCluster(cl)
  cat(sprintf("  %.1f min\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  saveRDS(perm, PF)
}

cat("\n=== permutation tests (sea state shuffled within trips) ===\n")
res <- list()
for (y in c("wt5", "len5")) {
  o  <- max(abs(obs[[y]]$wave)); nl <- perm$stat[perm$y == y]
  pv <- (1 + sum(nl >= o)) / (1 + length(nl))
  q95 <- quantile(nl, .95); base <- qlogis(p0[[y]])
  cat(sprintf("  %-5s observed %.4f | null median %.4f, 95th %.4f | p = %.3f\n",
              y, o, median(nl), q95, pv))
  cat(sprintf("        detectable effect: about %.1f percentage points of rounding\n",
              100*(plogis(base + q95) - plogis(base))))
  res[[y]] <- tibble(response = y, observed = o, null_median = median(nl),
                     null_q95 = q95, p = pv,
                     detectable_pp = 100*(plogis(base + q95) - plogis(base)))
}
res <- bind_rows(res)

cat(sprintf("\n  change in weight rounding detectable by this design: about %.1f percentage points\n",
            res$detectable_pp[res$response == "wt5"]))

write_csv(res, file.path(OUT, "TableR82_rounding_vs_seastate.csv"))
saveRDS(list(res = res, obs = obs, perm = perm,
             rates = c(wt5 = 100*mean(d$wt5), len5 = 100*mean(d$len5), n = nrow(d))),
        file.path(OUT, "rounding_vs_seastate.rds"))
message("53_rounding_vs_seastate.R complete")
