#!/usr/bin/env Rscript
# 69_exp069_figures.R - 4-Asset Dark Cyber figures for Study 69 (EXP-069)

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
})
library(mlbr)

lake <- default_lake()
out_dir <- file.path(lake, "data", "processed")
mod_dir <- file.path(lake, "models")
site_assets <- file.path(lake, "site", "assets")
dir.create(site_assets, recursive = TRUE, showWarnings = FALSE)

l2_df <- read_parquet(file.path(out_dir, "exp069_level2_oos_lift.parquet"))
bench_df <- read_parquet(file.path(out_dir, "exp069_c_gamesim_v2_pn21_oaa.parquet"))
stack_df <- read_parquet(file.path(out_dir, "exp069_stack_2026.parquet"))

dark_cyber <- theme_minimal(base_size = 12) +
  theme(
    plot.background = element_rect(fill = "#090d16", color = NA),
    panel.background = element_rect(fill = "#111827", color = NA),
    panel.grid.major = element_line(color = "#1e293b", linewidth = 0.4),
    panel.grid.minor = element_blank(),
    text = element_text(color = "#e2e8f0"),
    axis.text = element_text(color = "#94a3b8"),
    strip.text = element_text(color = "#38bdf8", face = "bold", size = 11),
    strip.background = element_rect(fill = "#0f172a", color = NA),
    plot.title = element_text(color = "#f8fafc", face = "bold", size = 14),
    plot.subtitle = element_text(color = "#94a3b8", size = 10),
    legend.background = element_rect(fill = "#090d16", color = NA),
    legend.key = element_rect(fill = "#111827", color = NA)
  )

# ==============================================================================
# Figure 1: PitchNet v2.1 Gold Leaderboards -> Locked 2025->2026 Level 2 OOS Lift
# ==============================================================================
f1_data <- l2_df %>%
  mutate(
    label = paste0(entity, "\n", gsub("_", " ", target)),
    label = factor(label, levels = c(
      "Pitcher\nHR rate", "Pitcher\nwOBA on BIP", "Pitcher\nK rate",
      "Batter\nHR rate", "Batter\nwOBA on BIP", "Batter\nK rate"
    ))
  ) %>%
  select(entity, target, label, yoy_r_raw, yoy_r_pn21, oos26_r2_base, oos26_r2_pn21, delta_rmse_pct, delta_r2)

f1_long <- bind_rows(
  f1_data %>% transmute(label, Panel = "A. Year-over-Year Stability (Pearson r)", Series = "Raw Realized Rate", Value = yoy_r_raw),
  f1_data %>% transmute(label, Panel = "A. Year-over-Year Stability (Pearson r)", Series = "PitchNet v2.1 EB Metric", Value = yoy_r_pn21),
  f1_data %>% transmute(label, Panel = "B. Locked 2026 OOS Projection R^2", Series = "Raw Baseline (Marcel)", Value = oos26_r2_base),
  f1_data %>% transmute(label, Panel = "B. Locked 2026 OOS Projection R^2", Series = "Raw + PitchNet v2.1", Value = oos26_r2_pn21)
) %>%
  mutate(
    Series = factor(Series, levels = c("Raw Realized Rate", "PitchNet v2.1 EB Metric",
                                       "Raw Baseline (Marcel)", "Raw + PitchNet v2.1")),
    is_pn = grepl("PitchNet", Series)
  )

p1 <- ggplot(f1_long, aes(x = label, y = Value, fill = is_pn)) +
  geom_col(position = position_dodge(width = 0.72), width = 0.65) +
  geom_text(aes(label = sprintf("%.3f", Value)),
            position = position_dodge(width = 0.72), vjust = -0.35,
            color = "#e2e8f0", size = 3.0) +
  facet_wrap(~Panel, ncol = 1, scales = "free_y") +
  scale_fill_manual(
    values = c("FALSE" = "#475569", "TRUE" = "#38bdf8"),
    labels = c("FALSE" = "Raw Observed Baseline", "TRUE" = "PitchNet v2.1 (4.53M Pitches)"),
    name = NULL
  ) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.18))) +
  labs(
    title = "EXP-069: PitchNet v2.1 Silver -> Gold Level 2 Out-of-Sample Lift (Locked 2025 -> 2026)",
    subtitle = "Pitcher HR% OOS R^2: 0.102 -> 0.158 (-3.13% RMSE); Pitcher wOBA_BIP R^2: -0.003 -> +0.052 (-2.76% RMSE)",
    x = NULL, y = "Metric Value"
  ) +
  dark_cyber +
  theme(legend.position = "top")

p1_clean <- mlbr_strip_plot_env(p1)
ggsave(file.path(mod_dir, "fig_69_pitchnet_v21_level2_oos_lift.png"), p1, width = 10.5, height = 7.6, dpi = 300, bg = "#090d16")
file.copy(file.path(mod_dir, "fig_69_pitchnet_v21_level2_oos_lift.png"),
          file.path(site_assets, "fig_69_pitchnet_v21_level2_oos_lift.png"), overwrite = TRUE)
saveRDS(p1_clean, file.path(mod_dir, "fig_69_pitchnet_v21_level2_oos_lift.rds"))
write_parquet(f1_data, file.path(mod_dir, "fig_69_pitchnet_v21_level2_oos_lift.parquet"), compression = "zstd")

w1 <- plot_ly(f1_data, x = ~label, y = ~oos26_r2_base, type = "bar", name = "Raw Baseline R^2",
              marker = list(color = "#475569"),
              text = ~sprintf("Base R2: %.4f", oos26_r2_base), hoverinfo = "text+x") %>%
  add_trace(y = ~oos26_r2_pn21, name = "Raw + PitchNet v2.1 R^2",
            marker = list(color = "#38bdf8"),
            text = ~sprintf("PN2.1 R2: %.4f (Delta RMSE: %+.2f%%)", oos26_r2_pn21, delta_rmse_pct),
            hoverinfo = "text+x") %>%
  layout(
    title = list(text = "EXP-069: Locked 2025->2026 Level 2 OOS R^2 Lift", font = list(color = "#f8fafc")),
    barmode = "group",
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
    font = list(color = "#e2e8f0"),
    xaxis = list(title = "", gridcolor = "#1e293b"),
    yaxis = list(title = "OOS 2026 R^2", gridcolor = "#1e293b")
  )
saveWidget(w1, file.path(mod_dir, "fig_69_pitchnet_v21_level2_oos_lift.html"), selfcontained = TRUE)

# ==============================================================================
# Figure 2: Orthogonal Statcast OAA Defense + Bottom-Up MC / Top-Down Macro Stack
# ==============================================================================
f2_stack <- stack_df %>%
  mutate(pct_mc = 100 * w_mc,
         is_best = ml_ll == min(ml_ll))

p2 <- ggplot(f2_stack, aes(x = pct_mc, y = ml_ll)) +
  geom_line(color = "#38bdf8", linewidth = 1.2) +
  geom_point(aes(color = is_best), size = 4) +
  geom_hline(yintercept = bench_df$ml_ll_hfa[bench_df$arm == "D0_C2_Baseline"],
             linetype = "dashed", color = "#f59e0b", linewidth = 0.7) +
  annotate("text", x = 82, y = bench_df$ml_ll_hfa[bench_df$arm == "D0_C2_Baseline"] + 0.00018,
           label = sprintf("EXP-068 C2 Baseline (%.5f)", bench_df$ml_ll_hfa[bench_df$arm == "D0_C2_Baseline"]),
           color = "#f59e0b", size = 3.2, hjust = 0.5) +
  geom_text(aes(label = sprintf("%.5f\n(AUC %.4f)", ml_ll, ml_auc)),
            vjust = -0.85, color = "#e2e8f0", size = 3.1) +
  scale_color_manual(values = c("FALSE" = "#38bdf8", "TRUE" = "#10b981"), guide = "none") +
  scale_x_continuous(breaks = c(0, 25, 40, 50, 65, 100), labels = function(x) paste0(x, "%")) +
  scale_y_continuous(expand = expansion(mult = c(0.10, 0.22))) +
  labs(
    title = "EXP-069: Bottom-Up C99 GameSimulator (Orthogonal OAA) + Top-Down Macro Elo Stack",
    subtitle = "Locked 2026 (n = 2,429 games): 50/50 Logit Stack hits 0.68146 LL (-17.1 bps vs MC, -25.9 bps vs Macro Elo, P<0 = 98.0%)",
    x = "Weight on Bottom-Up C99 GameSimulator v2 (D2 Orthogonal OAA)",
    y = "Locked 2026 Full-Game Moneyline LogLoss (Lower = Better)"
  ) +
  dark_cyber

p2_clean <- mlbr_strip_plot_env(p2)
ggsave(file.path(mod_dir, "fig_69_oaa_defense_and_hybrid_stack.png"), p2, width = 10.5, height = 6.2, dpi = 300, bg = "#090d16")
file.copy(file.path(mod_dir, "fig_69_oaa_defense_and_hybrid_stack.png"),
          file.path(site_assets, "fig_69_oaa_defense_and_hybrid_stack.png"), overwrite = TRUE)
saveRDS(p2_clean, file.path(mod_dir, "fig_69_oaa_defense_and_hybrid_stack.rds"))
write_parquet(f2_stack, file.path(mod_dir, "fig_69_oaa_defense_and_hybrid_stack.parquet"), compression = "zstd")

w2 <- plot_ly(f2_stack, x = ~pct_mc, y = ~ml_ll, type = "scatter", mode = "lines+markers",
              line = list(color = "#38bdf8", width = 3),
              marker = list(size = 10, color = ifelse(f2_stack$is_best, "#10b981", "#38bdf8")),
              text = ~sprintf("%s<br>ML LL: %.5f<br>AUC: %.4f<br>Brier: %.5f", model, ml_ll, ml_auc, ml_brier),
              hoverinfo = "text") %>%
  layout(
    title = list(text = "EXP-069: Bottom-Up C99 MC + Top-Down Macro Elo Stack (Locked 2026)", font = list(color = "#f8fafc")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
    font = list(color = "#e2e8f0"),
    xaxis = list(title = "% Weight on Bottom-Up C99 MC (D2 Orthogonal OAA)", gridcolor = "#1e293b"),
    yaxis = list(title = "Full-Game Moneyline LogLoss", gridcolor = "#1e293b")
  )
saveWidget(w2, file.path(mod_dir, "fig_69_oaa_defense_and_hybrid_stack.html"), selfcontained = TRUE)

cat("Saved all 4-asset figures for EXP-069 cleanly!\n")
cat(sprintf("RDS sizes: %.1f KB, %.1f KB\n",
            file.info(file.path(mod_dir, "fig_69_pitchnet_v21_level2_oos_lift.rds"))$size / 1024,
            file.info(file.path(mod_dir, "fig_69_oaa_defense_and_hybrid_stack.rds"))$size / 1024))
