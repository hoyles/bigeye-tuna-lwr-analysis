# ==============================================================================
# 47_setvar_sexratio.R
# -- observer, trip, and set variation in recorded sex ratio
#
# Sections 3.6 and 4.3, Supplementary Text S3, Table 5. Retained dataset (every
# retained fish of known sex). Whether the differences between observers in the
# proportion of fish recorded as male belong to the trips they worked or to
# variation between sets.
#   (1) Without a model: overdispersion of the proportion male among sets within
#       trips, against binomial data simulated on the same set sizes and trip
#       proportions, with its power against beta-binomial alternatives.
#   (2) Binomial GAMs with observer and trip effects (models A and B), and a model
#       with a set effect fitted to the sets with at least four fish.
# ENGINE: gam(REML), binomial. TIMING: 20-40 min.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
set.seed(20260830)

JOBDIR <- file.path(OUT, "setvar_jobs")
if (!dir.exists(JOBDIR)) dir.create(JOBDIR, recursive = TRUE)

# ------------------------------------------------------------------------------
# Data: ALL retained RGT fish, not one per set
# ------------------------------------------------------------------------------
DROP <- readRDS(file.path(OUT, "final_dataset.rds"))$DROP
d0 <- da2 %>%
  filter(processtype == "RGT", year >= 2015, year <= 2022, sex %in% c("F", "M"),
         length >= 70, length <= 200, hbf > 10, !obs_name %in% DROP) %>%
  mutate(male = as.integer(sex == "M"), loglen = log(length), lon = lon360(lon),
         obs_name = factor(obs_name), tripf = factor(tripID),
         setf = factor(setid), yrf = factor(year)) %>%
  as.data.frame()

# NOTE: setid arrives as a factor carrying 27,535 levels of which only 14,570 are
# used. table(setid) therefore counts empty levels and reports a median set size
# of 1. Use count() / n_distinct(), never table(), on these identifiers.
setn <- d0 %>% count(setid, name = "k") %>% pull(k)
cat(sprintf("ALL RETAINED RGT FISH: %d fish | %d sets | %d trips | %d observers | %.2f%% male\n",
            nrow(d0), n_distinct(d0$setid), n_distinct(d0$tripID),
            n_distinct(d0$obs_name), 100 * mean(d0$male)))
cat(sprintf("  fish per set: mean %.2f, median %d, quartiles %d-%d, max %d\n",
            mean(setn), median(setn), quantile(setn, .25), quantile(setn, .75), max(setn)))
cat(sprintf("  sets with >=2 fish: %d (%.0f%%), carrying %.0f%% of fish\n",
            sum(setn >= 2), 100 * mean(setn >= 2),
            100 * sum(setn[setn >= 2]) / sum(setn)))

# ------------------------------------------------------------------------------
# The confounding structure, which limits what any of this can say
# ------------------------------------------------------------------------------
tr_per_ob <- d0 %>% group_by(obs_name) %>%
  summarise(ntrip = n_distinct(tripID), n = dplyr::n(), .groups = "drop")
ob_per_tr <- d0 %>% group_by(tripID) %>%
  summarise(nobs = n_distinct(obs_name), .groups = "drop")
cat(sprintf("\nDESIGN: every trip has exactly one observer: %s\n", all(ob_per_tr$nobs == 1)))
cat(sprintf("  trips per observer: median %d; %d of %d observers worked a single trip\n",
            median(tr_per_ob$ntrip), sum(tr_per_ob$ntrip == 1), nrow(tr_per_ob)))
cat(sprintf("  observers with >=2 trips: %d (%.0f%% of fish); >=3 trips: %d (%.0f%% of fish)\n",
            sum(tr_per_ob$ntrip >= 2), 100 * sum(tr_per_ob$n[tr_per_ob$ntrip >= 2]) / sum(tr_per_ob$n),
            sum(tr_per_ob$ntrip >= 3), 100 * sum(tr_per_ob$n[tr_per_ob$ntrip >= 3]) / sum(tr_per_ob$n)))
cat("  For a single-trip observer the observer and trip effects are aliased; the\n")
cat("  split rests on the observers who worked more than one trip.\n")

# ==============================================================================
# PART 1 -- model-free evidence on between-set variation
# ==============================================================================
s <- d0 %>% group_by(tripID, setid) %>%
  summarise(n = dplyr::n(), k = sum(male), .groups = "drop")
p_all <- sum(s$k) / sum(s$n)

cat("\n=== single-sex sets: observed vs binomial expectation ===\n")
cat(sprintf("  p = %.4f, so a 2-fish set is single-sex with probability %.3f by chance\n",
            p_all, p_all^2 + (1 - p_all)^2))
ss_tab <- lapply(2:8, function(sz) {
  z <- s %>% filter(n == sz); if (!nrow(z)) return(NULL)
  tibble(set_size = sz, sets = nrow(z),
         obs_single = sum(z$k == sz | z$k == 0),
         exp_single = nrow(z) * (p_all^sz + (1 - p_all)^sz))
}) %>% bind_rows()
print(as.data.frame(ss_tab %>% mutate(ratio = obs_single / exp_single) %>%
                      mutate(across(where(is.numeric), ~round(.x, 2)))), row.names = FALSE)
s2 <- s %>% filter(n >= 2)
oP <- sum(s2$k == s2$n | s2$k == 0)
eP <- sum(p_all^s2$n + (1 - p_all)^s2$n)
cat(sprintf("  all sets with >=2 fish: %d single-sex observed, %.0f expected (%.2fx)\n",
            oP, eP, oP / eP))

# is there a sampling quota forcing balance? (it would also suppress variance)
sq <- d0 %>% group_by(setid) %>%
  summarise(nM = sum(male), nF = sum(1 - male), n = dplyr::n(), .groups = "drop")
exp_equal <- mean(vapply(sq$n, function(k)
  if (k %% 2) 0 else dbinom(k / 2, k, p_all), numeric(1)))
cat(sprintf("  sets with exactly equal numbers of each sex: %.1f%% observed vs %.1f%% expected\n",
            100 * mean(sq$nM == sq$nF), 100 * exp_equal))
cat("  -> no per-sex sampling quota; neither sex is capped at any set size\n")

# --- within-trip dispersion, calibrated by simulation --------------------------
sw <- s2 %>% group_by(tripID) %>% filter(dplyr::n() >= 2) %>% ungroup()
tf <- factor(sw$tripID)
stat <- function(k, n, tf) {
  pt <- ave(k, tf, FUN = sum) / ave(n, tf, FUN = sum)
  ok <- pt > 0 & pt < 1
  sum((k[ok] - n[ok] * pt[ok])^2 / (pt[ok] * (1 - pt[ok]))) - sum(n[ok])
}
pt_obs <- ave(sw$k, tf, FUN = sum) / ave(sw$n, tf, FUN = sum)
obs_stat <- stat(sw$k, sw$n, tf)

KEY <- script_key("47_setvar_sexratio.R", nrow(d))   # cache key: this code and these data
CALF <- file.path(JOBDIR, paste0("calibration_", KEY, ".rds"))
if (file.exists(CALF)) { cal <- readRDS(CALF); cat("\n  (calibration cached)\n") } else {
  NSIM <- 400
  null <- replicate(NSIM, stat(rbinom(nrow(sw), sw$n, pt_obs), sw$n, tf))
  powf <- function(icc, nrep = 120) {
    th <- (1 - icc) / icc; a <- pt_obs * th; b <- (1 - pt_obs) * th
    mean(replicate(nrep, {
      pi_ <- rbeta(nrow(sw), a, b)
      stat(rbinom(nrow(sw), sw$n, pi_), sw$n, tf) > quantile(null, .95) }))
  }
  cal <- list(null = null,
              power = vapply(c(.002, .005, .010, .020), powf, numeric(1)))
  saveRDS(cal, CALF)
}
null <- cal$null
Z <- (obs_stat - mean(null)) / sd(null)
Tn <- sum(sw$n * (sw$n - 1))
cat(sprintf("\n=== between-set variation WITHIN trip (model-free, simulation-calibrated) ===\n"))
cat(sprintf("  %d sets in %d trips, %d fish\n", nrow(sw), nlevels(tf), sum(sw$n)))
cat(sprintf("  statistic %.0f | null mean %.0f (sd %.0f) -> Z = %+.2f, p = %.3g\n",
            obs_stat, mean(null), sd(null), Z, 2 * pnorm(-abs(Z))))
cat(sprintf("  within-trip set ICC estimate %.5f (95%% upper bound %.5f)\n",
            (obs_stat - mean(null)) / Tn, (obs_stat - mean(null) + 1.96 * sd(null)) / Tn))
cat("  power to detect a within-trip set ICC of 0.002/0.005/0.010/0.020: ")
cat(sprintf("%.2f/%.2f/%.2f/%.2f\n", cal$power[1], cal$power[2], cal$power[3], cal$power[4]))

# ==============================================================================
# PART 2 -- models A and B under gam (quotable), and C on the informative subset
# ==============================================================================
SP   <- "te(lon, lat, mon, k = c(5,5,4), bs = c('cr','cr','cc'))"
BASE <- paste("male ~ s(loglen, k = 10) +", SP, "+ yrf + s(obs_name, bs='re')")
F_A  <- BASE
F_B  <- paste(BASE, "+ s(tripf, bs='re')")

sd_of <- function(m, lab) {
  labs <- vapply(m$smooth, function(z) z$label, character(1))
  i <- match(lab, labs); if (is.na(i)) return(NA_real_)
  sd(coef(m)[m$smooth[[i]]$first.para:m$smooth[[i]]$last.para])
}
edf_of <- function(m, lab) {
  labs <- vapply(m$smooth, function(z) z$label, character(1))
  i <- match(lab, labs); if (is.na(i)) return(NA_real_)
  sum(m$edf[m$smooth[[i]]$first.para:m$smooth[[i]]$last.para])
}
blup_of <- function(m, lab) {
  labs <- vapply(m$smooth, function(z) z$label, character(1))
  i <- match(lab, labs)
  coef(m)[m$smooth[[i]]$first.para:m$smooth[[i]]$last.para]
}

run_gam <- function(nm, form, data) {
  f <- file.path(JOBDIR, paste0("gam_", nm, "_", KEY, ".rds"))
  if (file.exists(f)) { cat(sprintf("  gam %s: cached\n", nm)); return(readRDS(f)) }
  cat(sprintf("\nfitting gam %s ...\n", nm)); t0 <- Sys.time()
  m <- gam(as.formula(form), data = data, family = binomial, method = "REML")
  mins <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
  cat(sprintf("  %.1f min\n", mins))
  o <- list(mins = mins, aic = AIC(m),
            sd_obs = sd_of(m, "s(obs_name)"), sd_trip = sd_of(m, "s(tripf)"),
            edf_obs = edf_of(m, "s(obs_name)"), edf_trip = edf_of(m, "s(tripf)"),
            blup_obs = blup_of(m, "s(obs_name)"))
  saveRDS(o, f); o
}
gA <- run_gam("A", F_A, d0)
gB <- run_gam("B", F_B, d0)

# --- model C on the sets that carry the information ---------------------------
MIN_FISH <- 4; CAP <- 40
big <- d0 %>% group_by(setid) %>% filter(dplyr::n() >= MIN_FISH) %>% ungroup()
dsub <- big %>% distinct(tripID, setid) %>% group_by(tripID) %>%
  slice_sample(n = CAP) %>% ungroup() %>%
  inner_join(big, by = c("tripID", "setid")) %>%
  mutate(obs_name = factor(obs_name), tripf = factor(tripID),
         setf = factor(setid), yrf = factor(year)) %>% as.data.frame()
cat(sprintf("\nINFORMATIVE SUBSET (sets with >=%d fish, <=%d sets/trip):\n", MIN_FISH, CAP))
cat(sprintf("  %d fish | %d sets | %d trips | %d observers | %.1f fish/set | %.1f%% male\n",
            nrow(dsub), nlevels(dsub$setf), nlevels(dsub$tripf),
            nlevels(dsub$obs_name), nrow(dsub) / nlevels(dsub$setf), 100 * mean(dsub$male)))

CF <- file.path(JOBDIR, paste0("subset_BC_", KEY, ".rds"))
if (file.exists(CF)) { sub_res <- readRDS(CF); cat("  (subset B/C cached)\n") } else {
  FF <- list(B = F_B, C = paste(F_B, "+ s(setf, bs='re')"))
  sub_res <- list()
  for (nm in names(FF)) {
    t0 <- Sys.time()
    m <- bam(as.formula(FF[[nm]]), data = dsub, family = binomial,
             method = "fREML", discrete = TRUE)
    sub_res[[nm]] <- list(
      mins = as.numeric(difftime(Sys.time(), t0, units = "mins")), aic = AIC(m),
      sd_obs = sd_of(m, "s(obs_name)"),  edf_obs  = edf_of(m, "s(obs_name)"),
      sd_trip = sd_of(m, "s(tripf)"),    edf_trip = edf_of(m, "s(tripf)"),
      sd_set = sd_of(m, "s(setf)"),      edf_set  = edf_of(m, "s(setf)"),
      sp = m$sp)
  }
  saveRDS(sub_res, CF)
}

# ------------------------------------------------------------------------------
# Report
# ------------------------------------------------------------------------------
p0 <- mean(d0$male)
as_pct <- function(sd_logit) {
  if (is.na(sd_logit)) return(NA_real_)
  100 * (plogis(qlogis(p0) + sd_logit) - plogis(qlogis(p0) - sd_logit)) / 2
}
res <- tibble(
  model = c("A: observer", "B: observer + trip"),
  engine = "gam(REML), all fish",
  sd_observer = c(gA$sd_obs, gB$sd_obs),
  sd_trip     = c(NA, gB$sd_trip),
  edf_observer = c(gA$edf_obs, gB$edf_obs),
  aic = c(gA$aic, gB$aic)) %>%
  mutate(observer_pct_points = vapply(sd_observer, as_pct, numeric(1)),
         trip_pct_points     = vapply(sd_trip,     as_pct, numeric(1)))
cat("\n=== observer variation in reported sex ratio, ALL fish, gam(REML) ===\n")
print(as.data.frame(res %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)
cat(sprintf("\n  observer SD %.4f -> %.4f on adding trip (%.0f%% retained); trip SD %.4f\n",
            gA$sd_obs, gB$sd_obs, 100 * gB$sd_obs / gA$sd_obs, gB$sd_trip))
cat(sprintf("  dAIC for adding trip: %+.1f\n", gB$aic - gA$aic))
cat(sprintf("  observer band at +/-1 SD: %.1f-%.1f%% male (A) vs %.1f-%.1f%% male (B)\n",
            100 * plogis(qlogis(p0) - gA$sd_obs), 100 * plogis(qlogis(p0) + gA$sd_obs),
            100 * plogis(qlogis(p0) - gB$sd_obs), 100 * plogis(qlogis(p0) + gB$sd_obs)))
cat(sprintf("  correlation of observer effects between A and B: %.3f\n",
            cor(gA$blup_obs, gB$blup_obs)))

cat("\n=== does a SET random effect change anything? (informative subset) ===\n")
cmp <- tibble(model = c("B: observer + trip", "C: observer + trip + set"),
              minutes = c(sub_res$B$mins, sub_res$C$mins),
              sd_observer = c(sub_res$B$sd_obs, sub_res$C$sd_obs),
              sd_trip = c(sub_res$B$sd_trip, sub_res$C$sd_trip),
              sd_set = c(NA, sub_res$C$sd_set),
              edf_set = c(NA, sub_res$C$edf_set),
              aic = c(sub_res$B$aic, sub_res$C$aic))
print(as.data.frame(cmp %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)
cat(sprintf("\n  set term: edf %.2f on %d levels; dAIC(C-B) %+.2f\n",
            sub_res$C$edf_set, nlevels(dsub$setf), sub_res$C$aic - sub_res$B$aic))


write_csv(res, file.path(OUT, "TableR72_sexratio_all_fish_gam.csv"))
write_csv(cmp, file.path(OUT, "TableR73_setvar_subset.csv"))
write_csv(ss_tab, file.path(OUT, "TableR74_single_sex_sets.csv"))
saveRDS(list(res = res, cmp = cmp, r_obs_AB = cor(gA$blup_obs, gB$blup_obs), single_sex = ss_tab, Z = Z, power = cal$power,
             icc_hat = (obs_stat - mean(null)) / Tn,
             icc_ub = (obs_stat - mean(null) + 1.96 * sd(null)) / Tn,
             design = list(trips_per_observer = tr_per_ob, obs_per_trip = ob_per_tr)),
        file.path(OUT, "setvar_sexratio.rds"))
message("47_setvar_sexratio.R complete")
