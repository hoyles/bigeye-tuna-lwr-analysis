# ==============================================================================
# 88_rgg_rgt_cells.R
# -- do the two periods share a spatial pattern?
#
# Supplementary Text S2.3. The RGG analysis dataset (2009-2014, 45_) and the
# analysis dataset (2015-2022, 32_). Model A with a cell factor in place of
# te(lon, lat, mon), fitted to each period for cells of 5, 10, and 15 degrees. A
# cell enters if it holds at least 25 fish from at least two observers. Cell
# effects are predicted at the common mean log length with observer and trip
# effects excluded, centred on the cells shared by both periods, and correlated.
# ENGINE: gam(ML), scaled-t, gamma = 1.4. TIMING: six fits on 6 workers, 10-15 min.
# Run from the repository root after R/00_setup.R; see README.md for the order.
# ==============================================================================

source("R/00_setup.R")
suppressMessages({ library(digest); library(parallel) })
JOBDIR <- file.path(OUT, "rgg_rgt_cells_jobs"); dir.create(JOBDIR, showWarnings = FALSE)
MIN_FISH <- 25; MIN_OBS <- 2; CELLS <- c(5, 10, 15); METHOD <- "ML"
FORM <- "logwt ~ s(loglen, k = 20) + s(obs_name, bs = 're') + s(tripf, bs = 're') + s(loglen_c, tripf, bs = 're') + sexf + yrf + cellf"

prep <- function(dd) {
  dd <- as.data.frame(dd)
  dd %>% mutate(obs_name = factor(obs_name), tripf = factor(tripf), sexf = factor(sexf), yrf = factor(yrf))
}
D <- list(RGG = prep(readRDS(file.path(OUT, "rgg_dataset.rds"))$d),
          RGT = prep(readRDS(file.path(OUT, "final_dataset.rds"))$d))
for (p in names(D)) cat(sprintf("%s: %d fish | %d observers | %d trips | %d-%d\n", p, nrow(D[[p]]),
    nlevels(D[[p]]$obs_name), nlevels(D[[p]]$tripf), min(D[[p]]$year), max(D[[p]]$year)))
ref_loglen <- mean(c(D$RGG$loglen, D$RGT$loglen))

cellify <- function(dd, cell) {
  dd$cellf <- factor(paste0(floor(dd$lon / cell) * cell + cell / 2, "_", floor(dd$lat / cell) * cell + cell / 2))
  ok <- dd %>% group_by(cellf) %>% summarise(fish = n(), obs = n_distinct(obs_name), .groups = "drop") %>%
    filter(fish >= MIN_FISH, obs >= MIN_OBS) %>% pull(cellf)
  droplevels(dd[dd$cellf %in% ok, ])
}
jobs <- expand.grid(period = names(D), cell = CELLS, stringsAsFactors = FALSE)
jobs$file <- file.path(JOBDIR, sprintf("%s_c%02d_%s_%s.rds", jobs$period, jobs$cell,
                                      substr(digest(paste(FORM, METHOD)), 1, 8), METHOD))

fit_job <- function(i) {
  if (file.exists(jobs$file[i])) return(jobs$file[i])
  dd <- cellify(D[[jobs$period[i]]], jobs$cell[i])
  t0 <- Sys.time()
  m <- gam(as.formula(FORM), data = dd, family = scat, method = METHOD, gamma = 1.4)
  m$fit_minutes <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
  saveRDS(m, jobs$file[i]); jobs$file[i]
}
todo <- which(!file.exists(jobs$file))
cat(sprintf("%d fits to run, %d cached\n", length(todo), nrow(jobs) - length(todo)))
if (length(todo)) {
  cl <- makeCluster(min(6, length(todo)))
  clusterExport(cl, c("D", "jobs", "cellify", "FORM", "METHOD", "MIN_FISH", "MIN_OBS", "LIB"), envir = environment())
  clusterEvalQ(cl, { .libPaths(LIB)
                     suppressMessages({ library(mgcv); library(dplyr) }) })
  t0 <- Sys.time(); invisible(parLapply(cl, todo, fit_job)); stopCluster(cl)
  cat(sprintf("fits done in %.1f min\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}

effects <- function(i) {
  m <- readRDS(jobs$file[i]); dd <- m$model
  lv <- levels(dd$cellf)
  nd <- data.frame(cellf = factor(lv, levels = lv), loglen = ref_loglen, loglen_c = 0,
                   sexf = factor(levels(dd$sexf)[1], levels = levels(dd$sexf)),
                   yrf = factor(levels(dd$yrf)[1], levels = levels(dd$yrf)),
                   obs_name = factor(levels(dd$obs_name)[1], levels = levels(dd$obs_name)),
                   tripf = factor(levels(dd$tripf)[1], levels = levels(dd$tripf)))
  p <- predict(m, nd, se.fit = TRUE, exclude = c("s(obs_name)", "s(tripf)", "s(loglen_c,tripf)"))
  tibble(cellf = lv, est = as.numeric(p$fit) - mean(as.numeric(p$fit)), se = as.numeric(p$se.fit),
         n = as.numeric(table(dd$cellf)), minutes = m$fit_minutes)
}
res <- list(); joins <- list()
for (cell in CELLS) {
  A <- effects(which(jobs$period == "RGG" & jobs$cell == cell))
  B <- effects(which(jobs$period == "RGT" & jobs$cell == cell))
  j <- inner_join(A, B, by = "cellf", suffix = c("_rgg", "_rgt"))
  j$est_rgg <- j$est_rgg - mean(j$est_rgg); j$est_rgt <- j$est_rgt - mean(j$est_rgt)
  ct <- cor.test(j$est_rgg, j$est_rgt); cv <- cov(j$est_rgg, j$est_rgt)
  cat(sprintf("--- %2d-degree cells: RGG %d, RGT %d, shared %d | r = %+.3f (95%% CI %+.3f to %+.3f, p = %.3f) | cov %+.6f\n",
              cell, nrow(A), nrow(B), nrow(j), ct$estimate, ct$conf.int[1], ct$conf.int[2], ct$p.value, cv))
  res[[as.character(cell)]] <- tibble(cell = cell, n_rgg = nrow(A), n_rgt = nrow(B), shared = nrow(j),
    r = unname(ct$estimate), lo = ct$conf.int[1], hi = ct$conf.int[2], p = ct$p.value, cov = cv,
    sd_rgg = sd(j$est_rgg), sd_rgt = sd(j$est_rgt))
  joins[[as.character(cell)]] <- j
}
summ <- bind_rows(res)
cat("\n=== RGG against RGT cell effects, Model A terms with a cell factor, gam ML ===\n")
print(as.data.frame(summ %>% mutate(across(where(is.numeric), ~round(.x, 4)))), row.names = FALSE)
cat("fit minutes:", paste(sprintf("%s %d deg %.1f", jobs$period, jobs$cell,
    sapply(jobs$file, function(f) readRDS(f)$fit_minutes)), collapse = " | "), "\n")
write_csv(summ, file.path(OUT, "TableR135_rgg_rgt_cells_modelA.csv"))
saveRDS(list(summ = summ, joins = joins, form = FORM, method = METHOD), file.path(OUT, "rgg_rgt_cells.rds"))
message("88_rgg_rgt_cells.R complete")
