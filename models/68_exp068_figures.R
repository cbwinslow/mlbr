#!/usr/bin/env Rscript
# 68_exp068_figures.R - 4-Asset Dark Cyber Figures for EXP-068 (PitchNet v2.1 & C GameSimulator v2)

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
})

if (file.exists("pkg/mlbr/DESCRIPTION")) {
  pkgload::load_all("pkg/mlbr", quiet = TRUE)
} else {
  library(mlbr)
}

lake <- default_lake()
gold_dir <- file.path(lake, "data", "gold")
proc_dir <- file.path(lake, "data", "processed")
fig_dir <- "models"
site_assets <- file.path("site", "assets")

b20 <- read_parquet(file.path(gold_dir, "pitchnet_v2_2026_benchmark.parquet"))
b21 <- read_parquet(file.path(gold_dir, "pitchnet_v21_2026_benchmark.parquet"))
gs2 <- read_parquet(file.path(proc_dir, "exp068_c_gamesim_v2_benchmark.parquet"))

# Figure 1: PitchNet v2.0 vs v2.1 Head-to-Head Locked 2026 Comparison
cmp_df <- tibble::tibble(
  metric = factor(
    c("HR | In-Play (AUC)", "In-Play | Swing (AUC)", "Whiff | Swing (AUC)",
      "E[wOBA | BIP] (R²)", "Next-Pitch Top-2 (Acc)"),
    levels = rev(c("HR | In-Play (AUC)", "In-Play | Swing (AUC)", "Whiff | Swing (AUC)",
                   "E[wOBA | BIP] (R²)", "Next-Pitch Top-2 (Acc)"))
  ),
  v20 = c(
    b20$auc[b20$head == "hr_given_in_play"],
    b20$auc[b20$head == "in_play_given_swing"],
    b20$auc[b20$head == "whiff_given_swing"],
    b20$r2[b20$head == "xwoba_given_in_play"],
    b20$top2_acc[b20$head == "next_pitch_10class"]
  ),
  v21 = c(
    b21$auc[b21$head == "hr_given_in_play"],
    b21$auc[b21$head == "in_play_given_swing"],
    b21$auc[b21$head == "whiff_given_swing"],
    b21$r2[b21$head == "ewoba_from_bip_softmax"],
    b21$top2_acc[b21$head == "next_pitch_10class"]
  )
) %>%
  mutate(delta_bps = (v21 - v20) * 10000)

p1 <- mlbr_clean_plot(function(d) {
  d_long <- tidyr::pivot_longer(d, cols = c("v20", "v21"), names_to = "ver", values_to = "val")
  d_long$ver <- ifelse(d_long$ver == "v20", "PitchNet v2.0 (Huber)", "PitchNet v2.1 (4-Class BIP Softmax + EV)")
  ggplot2::ggplot(d_long, ggplot2::aes(x = metric, y = val, fill = ver)) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.68), width = 0.62) +
    ggplot2::geom_text(
      ggplot2::aes(label = sprintf("%.4f", val)),
      position = ggplot2::position_dodge(width = 0.68),
      hjust = -0.08, color = "#e2e8f0", size = 3.2
    ) +
    ggplot2::coord_flip(ylim = c(-0.02, 0.95)) +
    ggplot2::scale_fill_manual(values = c("#38bdf8", "#10b981")) +
    ggplot2::labs(
      title = "EXP-068: PitchNet v2.0 vs. v2.1 Locked 2026 Head-to-Head (714,073 Pitches)",
      subtitle = "4-Class BIP Softmax + Lagged EV/HardHit Priors flips E[wOBA|BIP] R² (-0.0034 -> +0.0312) & lifts HR AUC (+262 bps)",
      x = NULL, y = "Locked 2026 Metric Value (Higher is Better)", fill = NULL
    ) +
    ggplot2::theme_minimal(base_size = 11.5) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "#090d16", color = NA),
      panel.background = ggplot2::element_rect(fill = "#111827", color = NA),
      panel.grid.major = ggplot2::element_line(color = "#1e293b"),
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "top",
      text = ggplot2::element_text(color = "#e2e8f0"),
      axis.text = ggplot2::element_text(color = "#cbd5e1"),
      plot.title = ggplot2::element_text(color = "#38bdf8", face = "bold"),
      plot.subtitle = ggplot2::element_text(color = "#94a3b8")
    )
}, d = cmp_df)

w1 <- plotly::plot_ly(cmp_df, y = ~metric, x = ~v20, type = "bar", orientation = "h", name = "v2.0 (Huber)", marker = list(color = "#38bdf8")) %>%
  plotly::add_trace(x = ~v21, name = "v2.1 (BIP Softmax + EV)", marker = list(color = "#10b981")) %>%
  plotly::layout(
    barmode = "group",
    title = list(text = "EXP-068: PitchNet v2.0 vs v2.1 (Locked 2026 OOS)", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Metric Value", gridcolor = "#1e293b"),
    yaxis = list(title = "", gridcolor = "#1e293b")
  )

save_plot_assets(p1, "fig_68_pitchnet_v21_bip_softmax", dir = fig_dir, data = cmp_df, width = 11.5, height = 5.5, dpi = 300)
htmlwidgets::saveWidget(w1, file.path(fig_dir, "fig_68_pitchnet_v21_bip_softmax.html"), selfcontained = FALSE)
file.copy(file.path(fig_dir, "fig_68_pitchnet_v21_bip_softmax.png"),
          file.path(site_assets, "fig_68_pitchnet_v21_bip_softmax.png"), overwrite = TRUE)

# Figure 2: Native C GameSimulator v2 Benchmark (29.88M Simulated Games)
fig2_df <- gs2 %>%
  mutate(
    label = dplyr::recode(
      model,
      C0_A4_300sims = "C0: A4 (300 sims)",
      C1_A4_4000sims_C = "C1: A4 (4,000 sims C)",
      C2_Plus_TTO_Fatigue = "C2: +TTO Fatigue (4k)",
      C3_Plus_TeamDefense = "C3: +Team BABIP Def (4k)"
    ),
    label = factor(label, levels = label)
  )

p2 <- mlbr_clean_plot(function(d) {
  d_long <- tidyr::pivot_longer(d, cols = c("ml_auc", "sp_k_o55_auc"), names_to = "mkt", values_to = "auc")
  d_long$mkt <- ifelse(d_long$mkt == "ml_auc", "Full-Game Moneyline ROC AUC", "Starter Over 5.5 K ROC AUC")
  ggplot2::ggplot(d_long, ggplot2::aes(x = label, y = auc, fill = mkt)) +
    ggplot2::geom_col(width = 0.6, show.legend = FALSE) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.4f", auc)), vjust = -0.35, color = "#e2e8f0", size = 3.4) +
    ggplot2::facet_wrap(~mkt, scales = "free_y") +
    ggplot2::scale_fill_manual(values = c("#38bdf8", "#10b981")) +
    ggplot2::labs(
      title = "EXP-068: Native C99 GameSimulator v2 Across 2,429 Locked 2026 Games (29.88M Sims)",
      subtitle = "135,509 games/sec throughput | New mlbr Starter K Record (RMSE 2.2540, O5.5 AUC 0.7057)",
      x = NULL, y = "Locked 2026 ROC AUC"
    ) +
    ggplot2::theme_minimal(base_size = 11.5) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "#090d16", color = NA),
      panel.background = ggplot2::element_rect(fill = "#111827", color = NA),
      panel.grid.major = ggplot2::element_line(color = "#1e293b"),
      panel.grid.minor = ggplot2::element_blank(),
      strip.background = ggplot2::element_rect(fill = "#1e293b", color = NA),
      strip.text = ggplot2::element_text(color = "#38bdf8", face = "bold"),
      text = ggplot2::element_text(color = "#e2e8f0"),
      axis.text.x = ggplot2::element_text(color = "#cbd5e1", angle = 12, hjust = 1),
      axis.text.y = ggplot2::element_text(color = "#cbd5e1"),
      plot.title = ggplot2::element_text(color = "#38bdf8", face = "bold"),
      plot.subtitle = ggplot2::element_text(color = "#94a3b8")
    )
}, d = fig2_df)

w2 <- plotly::plot_ly(fig2_df, x = ~label, y = ~sp_k_o55_auc, type = "bar", marker = list(color = "#10b981"),
                      text = ~sprintf("%s<br>Time: %.1fs<br>ML LL: %.5f | AUC: %.4f<br>SP K RMSE: %.4f | O5.5 AUC: %.4f",
                                      label, elapsed_sec, ml_hfa_logloss, ml_auc, sp_k_rmse, sp_k_o55_auc),
                      hoverinfo = "text") %>%
  plotly::layout(
    title = list(text = "EXP-068: Native C GameSimulator v2 (4,000 sims/game)", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "", gridcolor = "#1e293b"),
    yaxis = list(title = "Starter Over 5.5 K ROC AUC", gridcolor = "#1e293b", range = c(0.68, 0.72))
  )

save_plot_assets(p2, "fig_68_c_gamesim_v2_ablation", dir = fig_dir, data = fig2_df, width = 11.5, height = 5.5, dpi = 300)
htmlwidgets::saveWidget(w2, file.path(fig_dir, "fig_68_c_gamesim_v2_ablation.html"), selfcontained = FALSE)
file.copy(file.path(fig_dir, "fig_68_c_gamesim_v2_ablation.png"),
          file.path(site_assets, "fig_68_c_gamesim_v2_ablation.png"), overwrite = TRUE)

unlink(Sys.glob(file.path(fig_dir, "fig_68_*_files")), recursive = TRUE)
cat("EXP-068 figures generated cleanly.\n")
