# ==============================================================================
# 94_time_variation.R
# -- regional, annual, and region-by-year variation
#
# Supplementary Text S2.3. Analysis dataset, region-by-year cells with at least
# 100 fish and 4 trips. Model A's length, observer, trip, and sex terms with random
# effects for region, year, and region by year in place of the spatial surface.
# Reports both the estimated SD (gam.vcomp) and the SD of the predicted effects
# for each component.
# ENGINE: gam(REML), scaled-t, gamma = 1 (variance components; section 3.4).
# TIMING: one fit, serial, 3-15 min.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
set.seed(20260830)

d <- readRDS(file.path(OUT, "final_dataset.rds"))$d
d$tripf    <- factor(d$tripf)
d$obs_name <- factor(d$obs_name)
d$yrf      <- factor(d$yrf)
d$regionf  <- factor(d$region)
d$regyr    <- factor(paste(d$regionf, d$yrf, sep = "_"))

MIN_FISH <- 100; MIN_TRIP <- 4                       # minimum fish and trips per cell
cells <- d %>% group_by(regionf, yrf) %>%
  summarise(fish = dplyr::n(), trips = n_distinct(tripf), .groups = "drop") %>%
  mutate(ok = fish >= MIN_FISH & trips >= MIN_TRIP)
keep <- cells %>% filter(ok) %>% mutate(key = paste(regionf, yrf, sep = "_")) %>% pull(key)
dm <- droplevels(d[d$regyr %in% keep, ])
cat(sprintf("modelled: %d fish | %d region-year cells | %d regions | %d years | %d trips\n",
            nrow(dm), nlevels(dm$regyr), nlevels(dm$regionf), nlevels(dm$yrf), nlevels(dm$tripf)))

FORM <- logwt ~ s(loglen, k = 20) + s(obs_name, bs = "re") + s(tripf, bs = "re") +
  s(loglen_c, tripf, bs = "re") +
  sexf + s(regionf, bs = "re") + s(yrf, bs = "re") + s(regyr, bs = "re")
t0 <- Sys.time()
m <- gam(FORM, data = dm, family = scat, method = "REML", gamma = 1)
mins <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
cat(sprintf("fitted in %.1f min\n", mins))

labs <- vapply(m$smooth, function(z) z$label, character(1))
pred_sd <- function(lab) { i <- match(lab, labs); sd(coef(m)[m$smooth[[i]]$first.para:m$smooth[[i]]$last.para]) }
vc <- gam.vcomp(m, rescale = FALSE)
vc <- if (is.list(vc)) vc$vc else vc
est_row <- function(lab) {
  r <- which(rownames(vc) == lab)
  if (length(r) == 0) return(c(NA, NA, NA))
  as.numeric(vc[r[1], c("std.dev", "lower", "upper")])
}
comp <- tibble(component = c("region", "year", "region x year", "trip", "observer"),
               label = c("s(regionf)", "s(yrf)", "s(regyr)", "s(tripf)", "s(obs_name)"))
E <- t(vapply(comp$label, est_row, numeric(3)))
comp <- comp %>% mutate(
  est_sd = E[, 1], est_lo = E[, 2], est_hi = E[, 3],
  est_pct = 100 * (exp(est_sd) - 1), est_pct_lo = 100 * (exp(est_lo) - 1), est_pct_hi = 100 * (exp(est_hi) - 1),
  pred_sd = vapply(label, pred_sd, numeric(1)), pred_pct = 100 * (exp(pred_sd) - 1))
print(as.data.frame(comp %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)


write_csv(comp, file.path(OUT, "TableR65_variance_components_rgt.csv"))
saveRDS(list(comp = comp, cells = cells, n = nrow(dm), minutes = mins,
             formula = deparse(FORM), gamma = 1, method = "REML"),
        file.path(OUT, "time_variation_within_rgt.rds"))
message("94_time_variation.R complete")
