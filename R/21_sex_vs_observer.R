# ==============================================================================
# 21_sex_vs_observer.R
# -- sex difference in weight at length within sets
#
# Section 4.7. Retained dataset (every retained fish, both sexes). Comparing a
# male and a female caught in the same set removes observer, trip, vessel, day,
# location, and gear; restricting to pairs of similar length also removes length.
# The second part asks whether the variation in sex ratio with length and region
# remains once an observer random effect is included.
# ENGINE AND TIMING: gam(ML) for the reference curve; a few minutes.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
set.seed(20260826)

b <- as.data.frame(da2 %>% filter(processtype == "RGT", year >= 2015, year <= 2022, sex %in% c("F", "M"), length >= 70, length <= 200, hbf > 10, !obs_name %in% readRDS(file.path(OUT, "final_dataset.rds"))$DROP) %>% filter(complete.cases(logwt, loglen, lon, lat, mon, obs_name, year))); b$lon <- lon360(b$lon)   # the retained dataset
b$obs_name <- factor(b$obs_name); b$sex <- factor(b$sex)

# ---------------------------------------------------------------------------
# A. WITHIN-SET PAIRED SEX DIFFERENCE
# ---------------------------------------------------------------------------
cat("=== A. within-set paired comparison of the sexes ===\n")
# common length smooth only -- no observer term, because pairing removes it
m0 <- gam(logwt ~ s(loglen, k = 20), data = b, family = scat, method = "ML", gamma = 1.4)
b$res <- residuals(m0, type = "response")

pairs <- b %>% group_by(setid) %>%
  filter(n_distinct(sex) == 2) %>%
  summarise(res_M = mean(res[sex == "M"]), res_F = mean(res[sex == "F"]),
            len_M = mean(length[sex == "M"]), len_F = mean(length[sex == "F"]),
            obs = first(obs_name), trip = first(tripID), .groups = "drop") %>%
  mutate(d = res_M - res_F, dlen = len_M - len_F, mlen = (len_M + len_F) / 2)
cat(sprintf("  paired sets: %d | observers: %d | trips: %d\n",
            nrow(pairs), n_distinct(pairs$obs), n_distinct(pairs$trip)))

tt <- t.test(pairs$d)
cat(sprintf("\n  ALL pairs: mean M-F = %+.5f log units (%.3f%%), 95%% CI [%.3f%%, %.3f%%], p = %s\n",
            mean(pairs$d), 100*(exp(mean(pairs$d))-1),
            100*(exp(tt$conf.int[1])-1), 100*(exp(tt$conf.int[2])-1),
            format.pval(tt$p.value, digits = 3)))
cat("  (length differs within a pair, so this conflates sex with the length difference)\n")

# restrict to pairs of similar length: removes the length confound too
sim <- pairs %>% filter(abs(dlen) <= 5)
tt2 <- t.test(sim$d)
cat(sprintf("\n  pairs within 5 cm: n = %d, mean M-F = %.3f%%, 95%% CI [%.3f%%, %.3f%%], p = %s\n",
            nrow(sim), 100*(exp(mean(sim$d))-1),
            100*(exp(tt2$conf.int[1])-1), 100*(exp(tt2$conf.int[2])-1),
            format.pval(tt2$p.value, digits = 3)))

cat("\n  by mean length of the pair (pairs within 5 cm):\n")
byl <- sim %>% mutate(lb = cut(mlen, c(70, 95, 110, 125, 140, 200))) %>%
  filter(!is.na(lb)) %>% group_by(lb) %>%
  summarise(n = n(), pct = 100*(exp(mean(d))-1),
            lo = 100*(exp(t.test(d)$conf.int[1])-1),
            hi = 100*(exp(t.test(d)$conf.int[2])-1), .groups = "drop")
print(as.data.frame(byl %>% mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)


# does the paired difference vary between observers?
cat("\n  variation of the paired sex difference BETWEEN observers:\n")
oo <- sim %>% group_by(obs) %>% filter(n() >= 20) %>%
  summarise(n = n(), d = mean(d), .groups = "drop")
cat(sprintf("   observers with >=20 pairs: %d | SD of their mean differences = %.4f\n",
            nrow(oo), sd(oo$d)))
cat(sprintf("   expected SD from sampling alone = %.4f\n",
            sqrt(mean(tapply(sim$d, sim$obs, var)[as.character(oo$obs)] / oo$n))))

# ---------------------------------------------------------------------------
# B. IS THE SEX-RATIO PATTERN AN OBSERVER EFFECT?
# ---------------------------------------------------------------------------
cat("\n=== B. sex ratio: biology or observer sexing behaviour? ===\n")
allf <- da2 %>% filter(processtype == "RGT", year >= 2015, year <= 2022,
                       sex %in% c("F", "M"), length >= 70, length <= 200, hbf > 10) %>%
  mutate(lb = cut(length, c(70, 110, 130, 150, 200)),
         regionf = factor(region), obs_name = factor(obs_name)) %>%
  filter(!is.na(lb), region %in% c(2, 3, 4, 6, 10)) %>%
  droplevels() %>% as.data.frame()

cat("  between-observer variation in overall sex ratio:\n")
os <- allf %>% group_by(obs_name) %>%
  summarise(n = n(), p = mean(sex == "M"), .groups = "drop") %>% filter(n >= 100)
cat(sprintf("   observers: %d | p(male): min %.3f, median %.3f, max %.3f, SD %.4f\n",
            nrow(os), min(os$p), median(os$p), max(os$p), sd(os$p)))
cat(sprintf("   binomial expectation for SD = %.4f -> design effect = %.2f\n",
            sqrt(mean(0.57*0.43/os$n)), var(os$p)/mean(0.57*0.43/os$n)))
cat("   (design effect >> 1 means observers really do differ in reported sex ratio)\n")

agg <- allf %>% group_by(obs_name, regionf, lb) %>%
  summarise(nm = sum(sex == "M"), nf = sum(sex == "F"), .groups = "drop") %>%
  filter(nm + nf >= 20)
cat(sprintf("\n  fitting sex-ratio models on %d observer x region x length cells\n", nrow(agg)))
g_int  <- gam(cbind(nm, nf) ~ regionf * lb + s(obs_name, bs = "re"),
              data = agg, family = binomial, method = "REML")
g_add  <- gam(cbind(nm, nf) ~ regionf + lb + s(obs_name, bs = "re"),
              data = agg, family = binomial, method = "REML")
g_int0 <- gam(cbind(nm, nf) ~ regionf * lb, data = agg, family = binomial, method = "REML")
g_add0 <- gam(cbind(nm, nf) ~ regionf + lb, data = agg, family = binomial, method = "REML")
cat(sprintf("   WITHOUT observer effect: dAIC(interaction - additive) = %+.1f\n",
            AIC(g_int0) - AIC(g_add0)))
cat(sprintf("   WITH    observer effect: dAIC(interaction - additive) = %+.1f\n",
            AIC(g_int) - AIC(g_add)))
sm <- summary(g_int)
cat(sprintf("   observer random effect: edf = %.1f of %d, p = %s\n",
            sm$s.table[1, "edf"], nlevels(agg$obs_name),
            format.pval(sm$s.table[1, "p-value"], digits = 3)))

saveRDS(list(pairs = pairs, sim = sim, byl = byl, os = os),
        file.path(OUT, "sex_vs_observer.rds"))
write_csv(byl, file.path(OUT, "TableR37_paired_sex_difference.csv"))
message("21_sex_vs_observer.R complete")
