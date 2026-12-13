# ==============================================================================
# 11_rounding_direction.R
# -- direction of weight rounding
#
# Section 4.6.5. All RGT fish 2015-2022 of both sexes that pass the data filters,
# before any observer is excluded. Three parts:
#   1. rounding simulated as round-to-nearest, upward and downward, and the
#      change in b under each;
#   2. for each remainder, the probability that a weight was moved to a multiple
#      of 5, with the observers who rounded least as the baseline. Rounding to
#      the nearest multiple implies equal probabilities for remainders 1 and 4
#      and for 2 and 3, tested by likelihood ratio;
#   3. within the observers who rounded most, the LWR residuals of fish whose
#      weight is a multiple of 5 against those whose weight is not.
# ENGINE AND TIMING: no GAM fits; maximum likelihood with optim(). A few minutes.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
set.seed(20260826)
NREP <- 25

allfish <- da2 %>%
  filter(processtype == "RGT", year >= 2015, year <= 2022, sex %in% c("F", "M"),
         length >= 70, length <= 200, hbf > 10) %>%
  mutate(wrem = weight %% 5, lrem = length %% 5)
obsr <- allfish %>% group_by(obs_name) %>%
  summarise(n = n(), p0_wt = mean(wrem == 0), .groups = "drop") %>% filter(n >= 100)
low  <- obsr$obs_name[obsr$p0_wt <= 0.24]
high <- obsr$obs_name[obsr$p0_wt >= 0.40]
base <- allfish %>% filter(obs_name %in% low) %>% as.data.frame()

# ---------------------------------------------------------------------------
# 1. SENSITIVITY OF THE SIMULATION TO THE DIRECTION ASSUMPTION
# ---------------------------------------------------------------------------
round_dir <- function(x, R, p, dir) {
  if (R <= 1 || p <= 0) return(x)
  i <- runif(length(x)) < p
  x[i] <- switch(dir,
                 nearest = round(x[i] / R) * R,
                 up      = ceiling(x[i] / R) * R,
                 down    = floor(x[i] / R) * R)
  x
}
fit_b <- function(len, wt) {
  ok <- len > 0 & wt > 0
  unname(coef(lm(log(wt[ok]) ~ log(len[ok]))))
}
b0 <- fit_b(base$length, base$weight)
LENS <- c(80, 120, 160); pred0 <- exp(b0[1] + b0[2] * log(LENS))
cat(sprintf("baseline b = %.5f\n\n", b0[2]))

cat("=== 1. sensitivity to rounding direction (weight rounded, R = 5) ===\n")
res <- list()
for (dir in c("nearest", "up", "down")) for (p in c(0.25, 1.00)) {
  rr <- t(replicate(NREP, {
    est <- fit_b(base$length, round_dir(base$weight, 5, p, dir))
    c(est[2], exp(est[1] + est[2] * log(LENS)))
  }))
  res[[length(res) + 1]] <- tibble(direction = dir, p = p, b = mean(rr[, 1]),
    b_pct = 100 * (mean(rr[, 1]) - b0[2]) / b0[2],
    wt80_pct  = 100 * (mean(rr[, 2]) - pred0[1]) / pred0[1],
    wt120_pct = 100 * (mean(rr[, 3]) - pred0[2]) / pred0[2],
    wt160_pct = 100 * (mean(rr[, 4]) - pred0[3]) / pred0[3])
}
S <- bind_rows(res)
print(as.data.frame(S %>% mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)
cat("\n(mean weight of baseline fish:", round(mean(base$weight), 1), "kg)\n")

# ---------------------------------------------------------------------------
# 2. REMAINDER-BASED TEST OF SYMMETRY
# ---------------------------------------------------------------------------
cat("\n=== 2. remainder-based test of rounding symmetry ===\n")
nlow  <- as.numeric(table(factor(allfish$wrem[allfish$obs_name %in% low],  levels = 0:4)))
nhigh <- as.numeric(table(factor(allfish$wrem[allfish$obs_name %in% high], levels = 0:4)))
plow <- nlow / sum(nlow)
cat("baseline (low rounders) remainder distribution:", round(plow, 4), "\n")
cat("high rounders            :", round(nhigh / sum(nhigh), 4), "\n\n")

# a[r] = P(a measurement with true remainder r was rounded to a multiple of 5)
# expected high-rounder proportions given a = (a1,a2,a3,a4)
expect <- function(a) {
  a <- pmin(pmax(a, 1e-8), 1 - 1e-8)
  moved <- plow[2:5] * a
  c(plow[1] + sum(moved), plow[2:5] - moved)
}
negll <- function(par, symmetric) {
  a <- if (symmetric) c(par[1], par[2], par[2], par[1]) else par   # a1,a2,a3,a4
  e <- expect(a)
  if (any(e <= 0)) return(1e10)
  -sum(nhigh * log(e / sum(e)))
}
fit_sym <- optim(c(0.4, 0.1), negll, symmetric = TRUE,
                 method = "L-BFGS-B", lower = 1e-6, upper = 1 - 1e-6)
fit_asy <- optim(c(0.5, 0.15, 0.1, 0.5), negll, symmetric = FALSE,
                 method = "L-BFGS-B", lower = 1e-6, upper = 1 - 1e-6)
a_hat <- fit_asy$par
cat("estimated probability that a measurement was rounded, by true remainder:\n")
cat(sprintf("  rem 1 -> rounded DOWN 1 unit : a1 = %.4f\n", a_hat[1]))
cat(sprintf("  rem 2 -> rounded DOWN 2 units: a2 = %.4f\n", a_hat[2]))
cat(sprintf("  rem 3 -> rounded UP   2 units: a3 = %.4f\n", a_hat[3]))
cat(sprintf("  rem 4 -> rounded UP   1 unit : a4 = %.4f\n", a_hat[4]))
LR <- 2 * (fit_sym$value - fit_asy$value)
cat(sprintf("\nlikelihood-ratio test of symmetry (a1=a4, a2=a3): LR = %.2f on 2 df, p = %s\n",
            LR, format.pval(pchisq(LR, 2, lower.tail = FALSE), digits = 3)))

# net displacement implied
net <- plow[2]*a_hat[1]*(-1) + plow[3]*a_hat[2]*(-2) +
       plow[4]*a_hat[3]*(+2) + plow[5]*a_hat[4]*(+1)
cat(sprintf("implied net displacement = %+.4f kg per fish (%.3f%% of mean weight %.1f kg)\n",
            net, 100 * net / mean(allfish$weight), mean(allfish$weight)))

# bootstrap CI on the net displacement
bs <- replicate(2000, {
  nb <- as.numeric(rmultinom(1, sum(nhigh), nhigh / sum(nhigh)))
  nlb <- as.numeric(rmultinom(1, sum(nlow), plow))
  pl <- nlb / sum(nlb)
  ex <- function(a) { m <- pl[2:5] * a; c(pl[1] + sum(m), pl[2:5] - m) }
  nl2 <- function(par) { e <- ex(pmin(pmax(par, 1e-8), 1-1e-8))
                         if (any(e <= 0)) return(1e10); -sum(nb * log(e / sum(e))) }
  o <- optim(c(0.5, 0.15, 0.1, 0.5), nl2, method = "L-BFGS-B",
             lower = 1e-6, upper = 1-1e-6)$par
  pl[2]*o[1]*(-1) + pl[3]*o[2]*(-2) + pl[4]*o[3]*(+2) + pl[5]*o[4]*(+1)
})
cat(sprintf("bootstrap 95%% CI for net displacement: [%+.4f, %+.4f] kg\n",
            quantile(bs, 0.025), quantile(bs, 0.975)))

# ---------------------------------------------------------------------------
# 3. RESIDUAL-BASED TEST (independent of the remainder logic)
# ---------------------------------------------------------------------------
cat("\n=== 3. residual test: are multiple-of-5 weights systematically heavy? ===\n")
dd <- allfish %>% filter(obs_name %in% high) %>% droplevels() %>% as.data.frame()
m <- gam(logwt ~ s(loglen, k = 20) + s(obs_name, bs = "re"), data = dd,
         family = scat, method = "ML", gamma = 1.4)
dd$res <- residuals(m, type = "response")
dd$is5 <- dd$wrem == 0
sm <- dd %>% group_by(is5) %>%
  summarise(n = n(), mean_res = mean(res), se = sd(res) / sqrt(n()), .groups = "drop")
print(as.data.frame(sm %>% mutate(across(where(is.numeric), ~round(.x, 5)))), row.names = FALSE)
dif <- sm$mean_res[sm$is5] - sm$mean_res[!sm$is5]
sed <- sqrt(sum(sm$se^2))
cat(sprintf("\ndifference (multiple-of-5 minus other) = %+.5f log-units (%.3f%% in weight)\n",
            dif, 100 * (exp(dif) - 1)))
cat(sprintf("z = %.2f, p = %s\n", dif / sed, format.pval(2 * pnorm(-abs(dif / sed)), digits = 3)))
cat("\nsame test within low-rounding observers (should show nothing):\n")
dl <- allfish %>% filter(obs_name %in% low) %>% droplevels() %>% as.data.frame()
ml <- gam(logwt ~ s(loglen, k = 20) + s(obs_name, bs = "re"), data = dl,
          family = scat, method = "ML", gamma = 1.4)
dl$res <- residuals(ml, type = "response"); dl$is5 <- dl$wrem == 0
sl <- dl %>% group_by(is5) %>%
  summarise(n = n(), mean_res = mean(res), se = sd(res) / sqrt(n()), .groups = "drop")
difl <- sl$mean_res[sl$is5] - sl$mean_res[!sl$is5]; sedl <- sqrt(sum(sl$se^2))
cat(sprintf("  difference = %+.5f (%.3f%%), z = %.2f, p = %s\n", difl,
            100 * (exp(difl) - 1), difl / sedl,
            format.pval(2 * pnorm(-abs(difl / sedl)), digits = 3)))

saveRDS(list(S = S, a_hat = a_hat, LR = LR, net = net, bs = bs, sm = sm),
        file.path(OUT, "rounding_direction.rds"))
write_csv(S, file.path(OUT, "TableR25_direction_sensitivity.csv"))
message("11_rounding_direction.R complete")
