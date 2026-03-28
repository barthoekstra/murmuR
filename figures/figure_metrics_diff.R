library(tidyverse)
library(data.table)
library(ggh4x)

library(murmuR)
options(murmuR.data_path = "/data/birdcloudstorage-tvm/ibm-ml/data/")

out_path <- function(...) file.path("/data/birdcloudstorage-tvm/murmuR/output", ...)

# ===========================================================================
# Per-year metric comparison: dynamic vs radar
# ===========================================================================

# Reload predictions with pre-computed metric columns
metric_cols <- c("regr.rmse", "rsq", "regr.peaknights", "regr.propmig", "regr.propmigrtt", "regr.peakhours")

load_preds_metrics <- function(sampling) {
  preds_list <- list()
  for (radar in names(radars_named)) {
    for (season in names(months_seasons)) {
      pattern <- sprintf(
        murmuR_path("models/predictions/regr.rmse_%s/%s/%s_%s_*_%s_preds.RDS"),
        sampling, radar, radar, season, sampling
      )
      files <- Sys.glob(pattern)
      for (f in files) {
        dt <- readRDS(f)[, c("year", metric_cols), with = FALSE]
        dt <- unique(dt)
        dt[, `:=`(radar = radar, season = season, sampling = sampling)]
        preds_list[[length(preds_list) + 1]] <- dt
      }
    }
  }
  rbindlist(preds_list)
}

metrics <- rbindlist(lapply(c("dynamic", "radar"), load_preds_metrics))

metrics[, radar_human := fifelse(radar == "nlhrw", "Herwijnen", "Den Helder")]
metrics[, season_human := str_to_sentence(season)]
metrics[, sampling_human := fifelse(sampling == "dynamic", "Dynamic", "Radar only")]

metrics[, radar_human := factor(radar_human, levels = c("Den Helder", "Herwijnen"))]
metrics[, season_human := factor(season_human, levels = c("Spring", "Autumn"))]
metrics[, sampling_human := factor(sampling_human, levels = c("Dynamic", "Radar only"))]

# Pivot to long format for faceted plotting
metrics_long <- melt(metrics,
                     id.vars = c("year", "radar_human", "season_human", "sampling_human"),
                     measure.vars = metric_cols,
                     variable.name = "metric", value.name = "value")

# Human-readable metric labels (used for facet labeller via label_parsed)
metric_labels <- c(
  "regr.rmse"       = "RMSE",
  "rsq"             = "R2",
  "regr.peaknights" = "Peak nights (of 10)",
  "regr.peakhours"  = "Peak hours (of 100)",
  "regr.propmigrtt" = "% of migration"
)
metrics_long[, metric := factor(metric_labels[as.character(metric)],
                                levels = metric_labels)]
metrics_long <- metrics_long[!is.na(metric)]

# --- Difference plot: dynamic minus radar per year ---
# For "higher is better" metrics the diff is dynamic - radar (positive = dynamic better)
# For RMSE (lower is better) we flip: radar - dynamic (positive = dynamic better)
metrics_wide <- dcast(metrics_long,
                      year + radar_human + season_human + metric ~ sampling_human,
                      value.var = "value")

minimize_metrics <- c("RMSE")
metrics_wide[, diff := fifelse(metric %in% minimize_metrics,
                               `Radar only` - Dynamic,
                               Dynamic - `Radar only`)]

# Color bars by whether diff is above or below zero
metrics_wide[, dynamic_better := diff >= 0]

# Mean diff per metric × radar × season for the horizontal average line
mean_diff <- metrics_wide[, .(mean_diff = mean(diff, na.rm = TRUE)),
                          by = .(radar_human, season_human, metric)]
mean_diff[, mean_color := fifelse(mean_diff >= 0, "steelblue", "firebrick")]

ggplot(metrics_wide, aes(x = factor(year), y = diff, fill = dynamic_better)) +
  geom_hline(yintercept = 0, linetype = 1, color = "grey50", linewidth = 0.3) +
  geom_col(width = 0.7) +
  geom_hline(data = mean_diff, aes(yintercept = mean_diff),
             color = mean_diff$mean_color, linewidth = 0.6, linetype = 2) +
  scale_fill_manual(values = c("TRUE" = "steelblue", "FALSE" = "firebrick"),
                    guide = "none") +
  facet_grid2(
    vars(radar_human, season_human),
    vars(metric),
    strip = strip_nested(bleed = TRUE),
    scales = "free_y", independent = "y",
    labeller = labeller(metric = as_labeller(function(x) {
      sapply(x, function(label) {
        switch(label,
               "R2" = "R^2",
               "RMSE" = "RMSE",
               "Peak nights (of 10)" = "\"Peak nights (of 10)\"",
               "Peak hours (of 100)" = "\"Peak hours (of 100)\"",
               "% of migration" = "\"% of migration\"",
               label)
      })
    }, default = label_parsed))
  ) +
  labs(x = "Year",
       y = expression("Performance metric (" * phantom() %<-% " Radar-level sampling better | Dynamic sampling better " %->% phantom() * ")")) +
  theme_bw(base_size = 11) +
  theme(
    legend.position = "top",
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

ggsave(
  out_path("models/plots/pred_vs_obs/metrics_diff_by_year.pdf"),
  width = 14, height = 8, create.dir = TRUE
)
