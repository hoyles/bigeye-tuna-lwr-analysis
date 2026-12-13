# ==============================================================================
# 74_regional_nested_test.R
# -- regional exponents against the pooled exponent, allowing for shared fish
#
# Sections 4.3 and 5.2, Table 9. Every fish in a region is also in the pooled fit,
# so under a common exponent Var(b_region - b_pooled) = SE_region^2 - SE_pooled^2.
# Reads the regional and pooled estimates saved by 57_ and computes each test,
# with Holm and Benjamini-Hochberg adjustment across regions. The region-by-length
# interaction in 57_ and 61_ is the main test; these p values are descriptive.
# ENGINE AND TIMING: no model fitting; seconds.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")

pr <- read_csv(file.path(OUT, "TableR87_regional_with_trip_slope.csv"),
               show_col_types = FALSE) %>%
  mutate(region = as.character(region))

test_one <- function(sl) {
  p    <- pr %>% filter(slope == sl)
  pool <- p %>% filter(region == "All")
  r    <- p %>% filter(region != "All")
  stopifnot(nrow(pool) == 1)
  d      <- r$b - pool$b
  v_nest <- r$b_SE^2 - pool$b_SE^2
  if (any(v_nest <= 0))
    stop("a regional SE is below the pooled SE; the nested variance is undefined")
  tibble(region = r$region, trip_slope = sl, n = r$n, trips = r$trips,
         b = r$b, b_SE = r$b_SE, b_pool = pool$b, se_pool = pool$b_SE,
         z_regional_se = d / r$b_SE,
         z_independent = d / sqrt(r$b_SE^2 + pool$b_SE^2),
         z_nested      = d / sqrt(v_nest)) %>%
    mutate(p_regional_se = 2 * pnorm(-abs(z_regional_se)),
           p_independent = 2 * pnorm(-abs(z_independent)),
           p_nested      = 2 * pnorm(-abs(z_nested)),
           p_nested_holm = p.adjust(p_nested, "holm"),
           p_nested_bh   = p.adjust(p_nested, "BH"))
}

out <- bind_rows(test_one(FALSE), test_one(TRUE)) %>%
  arrange(desc(trip_slope), as.numeric(region))

for (sl in c(TRUE, FALSE)) {
  cat(sprintf("\n=== %s trip random slope ===\n", if (sl) "WITH" else "WITHOUT"))
  print(as.data.frame(out %>% filter(trip_slope == sl) %>%
    transmute(region, n, trips, b = round(b, 4), SE = round(b_SE, 4),
              z_regSE = round(z_regional_se, 2), p_regSE = round(p_regional_se, 3),
              z_indep = round(z_independent, 2), p_indep = round(p_independent, 3),
              z_nest = round(z_nested, 2), p_nest = signif(p_nested, 3),
              p_holm = signif(p_nested_holm, 2), p_bh = signif(p_nested_bh, 2))),
    row.names = FALSE)
}

s <- out %>% filter(trip_slope)
cat(sprintf("\nWith the trip slope: smallest nested p = %.3f (region %s); smallest Holm-adjusted p = %.2f\n",
            min(s$p_nested), s$region[which.min(s$p_nested)], min(s$p_nested_holm)))

write_csv(out, file.path(OUT, "TableR109_regional_vs_pooled_nested.csv"))
message("74_regional_nested_test.R complete")
