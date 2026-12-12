#!/usr/bin/env Rscript
# 67_pitchnet_v2_analysis_and_figures.R
# Generate 4-asset Dark Cyber figures for EXP-067 (PitchNet v2 vs. PitchNet v1 & EXP-065 Markov)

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

b_v2 <- read_parquet(file.path(gold_dir, "pitchnet_v2_2026_benchmark.parquet"))
curve <- read_parquet(file.path(gold_dir, "pitchnet_v2_training_curve.parquet"))
markov <- read_parquet(file.path(proc_dir, "exp065_markov_benchmark.parquet"))

# Figure 1: PitchNet v2 Locked 2026 Multi-Task ROC AUC across all 6 Binary Heads
fig1_df <- b_v2 %>%
  filter(!is.na(auc)) %>%
  mutate(
    head_label = dplyr::recode(
      head,
      cs_given_take = "Called Strike | Take (v1+v2)",
      k_pitch = "Strikeout Pitch (v1+v2)",
      swing = "Swing Probability (v1+v2)",
      whiff_given_swing = "Whiff | Swing (v1+v2)",
      in_play_given_swing = "In-Play | Swing (NEW v2)",
      hr_given_in_play = "Home Run | In-Play (NEW v2)"
    ),
    is_new = grepl("NEW v2", head_label),
    head_label = factor(head_label, levels = rev(head_label[order(-auc)]))
  )

p1 <- mlbr_clean_plot(function(d) {
  ggplot2::ggplot(d, ggplot2::aes(x = head_label, y = auc, fill = is_new)) +
    ggplot2::geom_col(width = 0.62) +
    ggplot2::geom_text(
      ggplot2::aes(label = sprintf("AUC %.4f | LL %.4f", auc, logloss)),
      hjust = -0.05, color = "#e2e8f0", size = 3.4
    ) +
    ggplot2::coord_flip(ylim = c(0, 1.25)) +
    ggplot2::scale_fill_manual(
      values = c("FALSE" = "#38bdf8", "TRUE" = "#10b981"),
      labels = c("FALSE" = "v1 Core Heads", "TRUE" = "NEW v2 Contact/Power Heads")
    ) +
    ggplot2::labs(
      title = "EXP-067: PitchNet v2 Locked 2026 Out-of-Sample Multi-Task Performance",
      subtitle = "Trained 2020-2024 (3.11M pitches), Val 2025 (710k), Locked OOS 2026 (714k) | ONNX Parity 7.63e-06",
      x = NULL, y = "Locked 2026 ROC AUC", fill = NULL
    ) +
    ggplot2::theme_minimal(base_size = 12) +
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
}, d = fig1_df)

w1 <- plotly::plot_ly(
  fig1_df, x = ~auc, y = ~head_label, type = "bar", orientation = "h",
  marker = list(color = ifelse(fig1_df$is_new, "#10b981", "#38bdf8")),
  text = ~sprintf("%s<br>AUC: %.4f<br>LogLoss: %.5f<br>Brier: %.5f<br>N: %s",
                  head_label, auc, logloss, brier, format(n, big.mark = ",")),
  hoverinfo = "text"
) %>%
  plotly::layout(
    title = list(text = "EXP-067: PitchNet v2 Locked 2026 Multi-Task ROC AUC", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "ROC AUC", gridcolor = "#1e293b", range = c(0, 1.05)),
    yaxis = list(title = "", gridcolor = "#1e293b")
  )

save_plot_assets(p1, "fig_67_pitchnet_v2_multitask_eval", dir = fig_dir, data = fig1_df,
                 width = 11, height = 5.5, dpi = 300)
htmlwidgets::saveWidget(w1, file.path(fig_dir, "fig_67_pitchnet_v2_multitask_eval.html"), selfcontained = FALSE)
file.copy(file.path(fig_dir, "fig_67_pitchnet_v2_multitask_eval.png"),
          file.path(site_assets, "fig_67_pitchnet_v2_multitask_eval.png"), overwrite = TRUE)

# Figure 2: Next-Pitch 10-Class Shootout: EXP-065 Hierarchical Markov vs PitchNet v2 Neural GRU
pn_nxt <- b_v2 %>% filter(head == "next_pitch_10class")
fig2_df <- bind_rows(
  markov %>%
    filter(model %in% c("M0_League_Marginal", "M2_Pitcher_Arsenal", "M3_Pitcher_Count_DM", "M4_Hier_Markov_2025Fit")) %>%
    transmute(
      model = dplyr::recode(
        model,
        M0_League_Marginal = "EXP-065 M0: League Marginal",
        M2_Pitcher_Arsenal = "EXP-065 M2: Pitcher Arsenal",
        M3_Pitcher_Count_DM = "EXP-065 M3: Pitcher Count DM",
        M4_Hier_Markov_2025Fit = "EXP-065 M4: Hier. Markov (Career ID)"
      ),
      logloss, brier, top1_acc, top2_acc, is_nn = FALSE
    ),
  tibble(
    model = "EXP-067 PitchNet v2: Causal GRU (Zero-Shot)",
    logloss = pn_nxt$logloss[1],
    brier = pn_nxt$brier[1],
    top1_acc = pn_nxt$top1_acc[1],
    top2_acc = pn_nxt$top2_acc[1],
    is_nn = TRUE
  )
) %>%
  mutate(model = factor(model, levels = rev(model)))

p2 <- mlbr_clean_plot(function(d) {
  ggplot2::ggplot(d, ggplot2::aes(x = model, y = logloss, fill = is_nn)) +
    ggplot2::geom_col(width = 0.62, show.legend = FALSE) +
    ggplot2::geom_text(
      ggplot2::aes(label = sprintf("LL %.4f | Top-1 %.1f%% | Top-2 %.1f%%",
                                   logloss, top1_acc * 100, top2_acc * 100)),
      hjust = -0.04, color = "#e2e8f0", size = 3.4
    ) +
    ggplot2::coord_flip(ylim = c(0, max(d$logloss) * 1.48)) +
    ggplot2::scale_fill_manual(values = c("FALSE" = "#38bdf8", "TRUE" = "#10b981")) +
    ggplot2::labs(
      title = "Next-Pitch 10-Class Shootout (Locked 2026 OOS): Bayesian Markov vs. PitchNet v2 GRU",
      subtitle = "PitchNet v2 infers live arsenal & tunneling zero-shot from within-outing pitches (no pitcher ID lookup)",
      x = NULL, y = "10-Class Cross-Entropy Log-Loss (Lower is Better)"
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "#090d16", color = NA),
      panel.background = ggplot2::element_rect(fill = "#111827", color = NA),
      panel.grid.major = ggplot2::element_line(color = "#1e293b"),
      panel.grid.minor = ggplot2::element_blank(),
      text = ggplot2::element_text(color = "#e2e8f0"),
      axis.text = ggplot2::element_text(color = "#cbd5e1"),
      plot.title = ggplot2::element_text(color = "#38bdf8", face = "bold"),
      plot.subtitle = ggplot2::element_text(color = "#94a3b8")
    )
}, d = fig2_df)

w2 <- plotly::plot_ly(
  fig2_df, x = ~logloss, y = ~model, type = "bar", orientation = "h",
  marker = list(color = ifelse(fig2_df$is_nn, "#10b981", "#38bdf8")),
  text = ~sprintf("%s<br>LogLoss: %.4f<br>Brier: %.4f<br>Top-1: %.2f%%<br>Top-2: %.2f%%",
                  model, logloss, brier, top1_acc * 100, top2_acc * 100),
  hoverinfo = "text"
) %>%
  plotly::layout(
    title = list(text = "EXP-067: Next-Pitch 10-Class Shootout (2026 OOS)", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "10-Class Log-Loss", gridcolor = "#1e293b"),
    yaxis = list(title = "", gridcolor = "#1e293b")
  )

save_plot_assets(p2, "fig_67_pitchnet_v2_vs_markov_nextpitch", dir = fig_dir, data = fig2_df,
                 width = 11.5, height = 5.5, dpi = 300)
htmlwidgets::saveWidget(w2, file.path(fig_dir, "fig_67_pitchnet_v2_vs_markov_nextpitch.html"), selfcontained = FALSE)
file.copy(file.path(fig_dir, "fig_67_pitchnet_v2_vs_markov_nextpitch.png"),
          file.path(site_assets, "fig_67_pitchnet_v2_vs_markov_nextpitch.png"), overwrite = TRUE)

unlink(Sys.glob(file.path(fig_dir, "fig_67_*_files")), recursive = TRUE)
cat("EXP-067 figures generated cleanly.\n")
