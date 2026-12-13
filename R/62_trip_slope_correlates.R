# ==============================================================================
# 62_trip_slope_correlates.R
# -- does any recorded variable explain the trip slopes?
#
# Section 4.6.3. Analysis dataset. The predicted trip slope of each trip is
# regressed on the variables recorded at trip level, and on trip means of those
# recorded per set. Because the predicted slopes are shrunk and of unequal
# precision, significance comes from permuting the slopes among trips (2,000
# times), not from the regression's own p values. Also reported: the share of slope
# variation that lies between observers.
# ENGINE: bam(discrete = TRUE), gamma = 1.4, for the slopes. TIMING: a few minutes.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
set.seed(20260831)
NPERM <- 2000

d <- readRDS(file.path(OUT, "final_dataset.rds"))$d
d <- d %>% mutate(obs_name = factor(obs_name), tripf = factor(tripf),
                  sexf = factor(sexf), yrf = factor(yrf),
                  loglen_c = loglen - mean(loglen)) %>% as.data.frame()

SP <- "te(lon, lat, mon, k = c(6,6,4), bs = c('cr','cr','cc'))"
m <- bam(as.formula(paste("logwt ~ s(loglen, k=20) + s(obs_name, bs='re') +",
                          "s(tripf, bs='re') + s(loglen_c, tripf, bs='re') + sexf +",
                          SP, "+ yrf")),
         data = d, family = scat, method = "fREML", discrete = TRUE, gamma = 1.4)
labs <- vapply(m$smooth, function(z) z$label, character(1))
blup <- function(lab) {
  i <- match(lab, labs)
  setNames(as.numeric(coef(m)[m$smooth[[i]]$first.para:m$smooth[[i]]$last.para]),
           levels(d$tripf))
}
sl <- blup("s(loglen_c,tripf)"); it <- blup("s(tripf)")
cat(sprintf("trip slope SD %.4f | trip intercept SD %.4f | cor %.3f\n",
            sd(sl), sd(it), cor(sl, it)))

# ------------------------------------------------------------------------------
# trip-level covariates: everything recorded that is a property of the trip
# ------------------------------------------------------------------------------
modal <- function(x) { x <- as.character(x); names(sort(table(x), decreasing = TRUE))[1] }
tr <- d %>% group_by(tripf) %>%
  summarise(n = dplyr::n(),
            observer = modal(obs_name), region = modal(region), year = modal(yrf),
            bait = modal(baitType), weather = modal(weather),
            hbf = mean(hbf, na.rm = TRUE),
            wave = mean(as.numeric(as.character(wavenum)), na.rm = TRUE),
            lightstick = mean(as.numeric(as.character(lightstick)), na.rm = TRUE),
            lunar = mean(lunar_illumination, na.rm = TRUE),
            lat = mean(lat), lon = mean(lon),
            mon_sin = mean(sin(2*pi*mon/12)), mon_cos = mean(cos(2*pi*mon/12)),
            mean_len = mean(length), sd_len = sd(loglen),
            len_range = diff(range(length)),
            .groups = "drop") %>%
  mutate(slope = sl[as.character(tripf)], intercept = it[as.character(tripf)],
         across(c(observer, region, year, bait, weather), factor)) %>%
  filter(!is.na(slope)) %>% as.data.frame()
cat(sprintf("%d trips with covariates | fish per trip: median %d (range %d-%d)\n",
            nrow(tr), median(tr$n), min(tr$n), max(tr$n)))

# ------------------------------------------------------------------------------
# 1. marginal: what does each covariate explain on its own?
# ------------------------------------------------------------------------------
CANDS <- c("observer", "region", "year", "bait", "weather", "hbf", "wave",
           "lightstick", "lunar", "lat", "lon", "mon_sin", "mon_cos",
           "mean_len", "sd_len", "len_range", "intercept")
r2_of <- function(v, dat, w = NULL) {
  f <- as.formula(paste("slope ~", v))
  fit <- try(if (is.null(w)) lm(f, data = dat) else lm(f, data = dat, weights = w),
             silent = TRUE)
  if (inherits(fit, "try-error")) return(c(r2 = NA, df = NA))
  c(r2 = summary(fit)$r.squared, df = length(coef(fit)) - 1)
}
marg <- bind_rows(lapply(CANDS, function(v) {
  a <- r2_of(v, tr); b <- r2_of(v, tr, tr$n)
  tibble(covariate = v, df = a["df"], r2 = a["r2"], r2_weighted = b["r2"])
})) %>% arrange(desc(r2))
cat("\n=== what each trip-level covariate explains of the between-trip slope ===\n")
print(as.data.frame(marg %>% mutate(across(where(is.numeric), ~round(.x, 4)))),
      row.names = FALSE)

# ------------------------------------------------------------------------------
# 2. everything recorded, together -- and a permutation null for it
# ------------------------------------------------------------------------------
OPS <- c("bait", "weather", "hbf", "wave", "lightstick", "lunar",
         "lat", "lon", "mon_sin", "mon_cos", "region", "year")
f_all <- as.formula(paste("slope ~", paste(OPS, collapse = " + ")))
fit_all <- lm(f_all, data = tr)
r2_all  <- summary(fit_all)$r.squared
adj_all <- summary(fit_all)$adj.r.squared
k_all   <- length(coef(fit_all)) - 1

perm_r2 <- replicate(NPERM, {
  z <- tr; z$slope <- sample(z$slope)
  summary(lm(f_all, data = z))$r.squared
})
p_all <- (1 + sum(perm_r2 >= r2_all)) / (1 + NPERM)
cat(sprintf("\n=== all recorded operational covariates together (%d parameters) ===\n", k_all))
cat(sprintf("  R2 = %.3f (adjusted %.3f)\n", r2_all, adj_all))
cat(sprintf("  permutation null: median R2 %.3f, 95th centile %.3f\n",
            median(perm_r2), quantile(perm_r2, .95)))
cat(sprintf("  p = %.3f over %d permutations\n", p_all, NPERM))
cat(sprintf("  => recorded operational variables explain %.0f%% of the between-trip\n",
            100*r2_all))
cat(sprintf("     variation in b, against %.0f%% expected by chance with this many\n",
            100*median(perm_r2)))
cat("     parameters. The adjusted figure is the one to quote.\n")

# ------------------------------------------------------------------------------
# 3. observer, for scale
# ------------------------------------------------------------------------------
r2_obs <- summary(lm(slope ~ observer, data = tr))$r.squared
perm_obs <- replicate(NPERM, {
  z <- tr; z$slope <- sample(z$slope)
  summary(lm(slope ~ observer, data = z))$r.squared })
p_obs <- (1 + sum(perm_obs >= r2_obs)) / (1 + NPERM)
cat(sprintf("\n=== observer, for comparison ===\n"))
cat(sprintf("  R2 = %.3f on %d observers | permutation median %.3f | p = %.3f\n",
            r2_obs, nlevels(tr$observer), median(perm_obs), p_obs))
cat(sprintf("\n  strongest single covariate other than observer: %s\n",
            marg$covariate[which.max(replace(marg$r2, marg$covariate == "observer", -1))]))
cat("\n  NOTE: the slopes are shrunk BLUPs of unequal precision, so these R2 values\n")
cat("  understate what a perfectly measured slope might reveal. The weighted column\n")
cat("  is the partial guard against that. Do not quote the regression's own\n")
cat("  p-values; the permutation null is the inference.\n")

write_csv(marg, file.path(OUT, "TableR94_trip_slope_marginal_r2.csv"))
write_csv(tr,   file.path(OUT, "TableR95_trip_slope_covariates.csv"))
saveRDS(list(marg = marg, r2_all = r2_all, adj_all = adj_all, p_all = p_all,
             perm_r2 = perm_r2, r2_obs = r2_obs, p_obs = p_obs, trips = tr),
        file.path(OUT, "trip_slope_correlates.rds"))
message("62_trip_slope_correlates.R complete")
