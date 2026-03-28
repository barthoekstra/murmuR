library(tidyverse)
library(data.table)

library(murmuR)
options(murmuR.data_path = "/data/birdcloudstorage-tvm/ibm-ml/data/")

out_path <- function(...) file.path("/data/birdcloudstorage-tvm/murmuR/output", ...)

# --- Load nr_birds and truth from prediction files ---
load_ibm_data <- function() {
  preds_list <- list()
  # Use dynamic predictions (nr_birds is the same across samplings)
  for (radar in names(radars_named)) {
    for (season in names(months_seasons)) {
      pattern <- sprintf(
        murmuR_path("models/predictions/regr.rmse_dynamic/%s/%s_%s_*_dynamic_preds.RDS"),
        radar, radar, season
      )
      files <- Sys.glob(pattern)
      for (f in files) {
        dt <- readRDS(f)[, .(year, height, datetime, truth, nr_birds)]
        dt[, `:=`(radar = radar, season = season)]
        preds_list[[length(preds_list) + 1]] <- dt
      }
    }
  }
  rbindlist(preds_list)
}

ibm <- load_ibm_data()

ibm[, radar_human := fifelse(radar == "nlhrw", "Herwijnen", "Den Helder")]
ibm[, season_human := str_to_sentence(season)]
ibm[, radar_human := factor(radar_human, levels = c("Den Helder", "Herwijnen"))]
ibm[, season_human := factor(season_human, levels = c("Spring", "Autumn"))]

# --- Identify top 10 peak nights per radar × season × year ---
ibm[, date := as.Date(datetime)]
ibm_nightly <- ibm[, .(
  vid      = sum(truth) * 0.05,
  nr_birds = sum(nr_birds)
), by = .(radar, season, radar_human, season_human, year, date)]

ibm_nightly[, vid_rank := rank(-vid, ties.method = "min"),
            by = .(radar, season, year)]
ibm_nightly[, is_peak := vid_rank <= 10]

# Merge peak flag back to per-height data
ibm <- merge(ibm, ibm_nightly[, .(radar, season, year, date, is_peak)],
             by = c("radar", "season", "year", "date"), all.x = TRUE)

obs_colors <- ggsci::pal_observable()(2)

# --- Per-year correlations (height-level): all nights + peak nights ---
cor_all <- ibm[, .(
  pearson  = cor(truth, nr_birds, method = "pearson"),
  spearman = cor(truth, nr_birds, method = "spearman"),
  n        = .N
), by = .(radar_human, season_human, year)]
cor_all[, subset := "All nights"]

cor_peak <- ibm[is_peak == TRUE, .(
  pearson  = cor(truth, nr_birds, method = "pearson"),
  spearman = cor(truth, nr_birds, method = "spearman"),
  n        = .N
), by = .(radar_human, season_human, year)]
cor_peak[, subset := "Peak nights (top 10)"]

cor_year <- rbindlist(list(cor_all, cor_peak))
cor_long <- melt(cor_year,
                 id.vars = c("radar_human", "season_human", "year", "n", "subset"),
                 measure.vars = c("pearson", "spearman"),
                 variable.name = "method", value.name = "correlation")
cor_long[, method := factor(str_to_sentence(method), levels = c("Pearson", "Spearman"))]
cor_long[, subset := factor(subset, levels = c("All nights", "Peak nights (top 10)"))]

ggplot(cor_long, aes(x = year, y = correlation, color = method, linetype = subset)) +
  geom_line(linewidth = 0.7) +
  geom_point(size = 2.5) +
  scale_color_manual(values = setNames(obs_colors, c("Pearson", "Spearman")),
                     name = "Correlation") +
  scale_linetype_manual(values = c("All nights" = "solid",
                                   "Peak nights (top 10)" = "dashed"),
                        name = NULL) +
  facet_grid(rows = vars(radar_human), cols = vars(season_human)) +
  labs(
    x = "Year",
    y = "Correlation (observed density vs. simulated nr. birds)"
  ) +
  theme_bw(base_size = 14) +
  theme(
    strip.background = element_rect(fill = "grey95"),
    legend.position = "top"
  )

ggsave(
  out_path("models/plots/ibm_correlation/correlation_by_year.pdf"),
  width = 10, height = 8, create.dir = TRUE
)

# --- Nightly aggregation: all nights + peak nights ---
cor_nightly_all <- ibm_nightly[, .(
  pearson  = cor(vid, nr_birds, method = "pearson"),
  spearman = cor(vid, nr_birds, method = "spearman"),
  n        = .N
), by = .(radar_human, season_human, year)]
cor_nightly_all[, subset := "All nights"]

cor_nightly_peak <- ibm_nightly[is_peak == TRUE, .(
  pearson  = cor(vid, nr_birds, method = "pearson"),
  spearman = cor(vid, nr_birds, method = "spearman"),
  n        = .N
), by = .(radar_human, season_human, year)]
cor_nightly_peak[, subset := "Peak nights (top 10)"]

cor_nightly <- rbindlist(list(cor_nightly_all, cor_nightly_peak))
cor_nightly_long <- melt(cor_nightly,
                         id.vars = c("radar_human", "season_human", "year", "n", "subset"),
                         measure.vars = c("pearson", "spearman"),
                         variable.name = "method", value.name = "correlation")
cor_nightly_long[, method := factor(str_to_sentence(method), levels = c("Pearson", "Spearman"))]
cor_nightly_long[, subset := factor(subset, levels = c("All nights", "Peak nights (top 10)"))]

ggplot(cor_nightly_long, aes(x = year, y = correlation, color = method, linetype = subset)) +
  geom_line(linewidth = 0.7) +
  geom_point(size = 2.5) +
  scale_color_manual(values = setNames(obs_colors, c("Pearson", "Spearman")),
                     name = "Correlation") +
  scale_linetype_manual(values = c("All nights" = "solid",
                                   "Peak nights (top 10)" = "dashed"),
                        name = NULL) +
  facet_grid(rows = vars(radar_human), cols = vars(season_human)) +
  labs(
    x = "Year",
    y = "Nightly correlation (observed VID vs. simulated nr. birds)"
  ) +
  theme_bw(base_size = 14) +
  theme(
    strip.background = element_rect(fill = "grey95"),
    legend.position = "top"
  )

ggsave(
  out_path("models/plots/ibm_correlation/correlation_nightly_by_year.pdf"),
  width = 10, height = 8, create.dir = TRUE
)
