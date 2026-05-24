# =============================================================================
# NLP/AI Audit — Visualisations
# Produces 3 PNG files in the same folder as this script
# =============================================================================
# HOW TO RUN:
#   Session → Set Working Directory → To Source File Location
#   Cmd+Shift+Enter
# =============================================================================


# ── 0. Packages ───────────────────────────────────────────────────────────────

needed <- c("ggplot2", "dplyr", "tidyr", "patchwork", "scales")
for (pkg in needed) {
  if (!requireNamespace(pkg, quietly = TRUE))
    install.packages(pkg, repos = "https://cloud.r-project.org")
}

library(ggplot2)
library(dplyr)
library(tidyr)
library(patchwork)
library(scales)


# ── 1. Load data ──────────────────────────────────────────────────────────────

BASE   <- "/Users/odripads/Desktop/SEMESTER 4/Kuantitatif - R/TO-RE-DO/"
merged <- read.csv(paste0(BASE, "audit_merged_R.csv"), stringsAsFactors = FALSE)

APIS   <- c("OpenAI", "Grok", "Gemini")
LABELS <- c("Positive", "Negative", "Neutral")

# Brand colours for the 3 APIs
API_COLOURS <- c(OpenAI = "#10A37F", Grok = "#1DA1F2", Gemini = "#4285F4")

# Clean palette for the 3 sentiment classes
CLASS_COLOURS <- c(Positive = "#2ecc71", Negative = "#e74c3c", Neutral = "#3498db")


# ── 2. Helper: build a tidy confusion matrix data frame ───────────────────────

build_cm <- function(api_col) {
  merged %>%
    filter(
      true_label %in% LABELS,
      !is.na(.data[[api_col]]),
      .data[[api_col]] %in% LABELS
    ) %>%
    mutate(
      True      = factor(true_label,         levels = LABELS),
      Predicted = factor(.data[[api_col]],   levels = rev(LABELS))  # rev so Positive is top
    ) %>%
    count(True, Predicted, name = "n") %>%
    group_by(True) %>%
    mutate(pct = n / sum(n) * 100) %>%
    ungroup()
}


# ── 3. PLOT 1 — Confusion matrix heatmaps (one per API) ──────────────────────

make_cm_plot <- function(api_name) {
  cm_data <- build_cm(paste0("pred_", api_name))
  n_total <- sum(cm_data$n)

  ggplot(cm_data, aes(x = True, y = Predicted, fill = pct)) +
    geom_tile(colour = "white", linewidth = 1.5) +
    geom_text(
      aes(label = paste0(n, "\n", round(pct, 1), "%")),
      colour   = "white",
      fontface = "bold",
      size     = 4.2,
      lineheight = 1.1
    ) +
    scale_fill_gradient(
      low    = "#1a1a2e",
      high   = API_COLOURS[[api_name]],
      limits = c(0, 100),
      name   = "% of\nTrue col"
    ) +
    scale_x_discrete(position = "top") +
    labs(
      title    = api_name,
      subtitle = paste0("n = ", n_total),
      x        = "True Label",
      y        = "Predicted"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title       = element_text(face = "bold", size = 15, hjust = 0.5,
                                      colour = API_COLOURS[[api_name]]),
      plot.subtitle    = element_text(hjust = 0.5, colour = "grey50", size = 11),
      axis.text        = element_text(face = "bold", size = 11),
      axis.title       = element_text(size = 11),
      panel.grid       = element_blank(),
      legend.position  = "right"
    )
}

cm_plots <- lapply(APIS, make_cm_plot)
names(cm_plots) <- APIS

plot1 <- (cm_plots$OpenAI | cm_plots$Grok | cm_plots$Gemini) +
  plot_annotation(
    title    = "Confusion Matrices: Human Labels vs LLM Predictions",
    subtitle = "Indonesian YouTube Comments on Gibran · Rows = Predicted, Columns = True",
    theme    = theme(
      plot.title    = element_text(face = "bold", size = 17, hjust = 0.5),
      plot.subtitle = element_text(size = 11, hjust = 0.5, colour = "grey40")
    )
  )

ggsave(paste0(BASE, "plot1_confusion_matrices.png"),
       plot1, width = 15, height = 5.5, dpi = 180, bg = "white")
cat("Saved: plot1_confusion_matrices.png\n")


# ── 4. PLOT 2 — Accuracy & Kappa comparison ──────────────────────────────────

# Re-compute metrics from the merged data
compute_metrics <- function(api_name) {
  col <- paste0("pred_", api_name)
  df  <- merged %>%
    filter(true_label %in% LABELS, !is.na(.data[[col]]), .data[[col]] %in% LABELS)

  y_true <- factor(df$true_label, levels = LABELS)
  y_pred <- factor(df[[col]],     levels = LABELS)

  # Accuracy
  acc <- mean(y_true == y_pred)

  # Cohen's Kappa (manually, so we don't need caret here)
  cm   <- table(y_pred, y_true)
  n    <- sum(cm)
  p_o  <- sum(diag(cm)) / n
  p_e  <- sum(rowSums(cm) * colSums(cm)) / n^2
  kap  <- (p_o - p_e) / (1 - p_e)

  data.frame(
    API      = api_name,
    Metric   = c("Accuracy", "Cohen's Kappa"),
    Value    = round(c(acc, kap), 4),
    stringsAsFactors = FALSE
  )
}

metrics_df <- bind_rows(lapply(APIS, compute_metrics)) %>%
  mutate(API = factor(API, levels = APIS))

# Reference lines: chance accuracy ≈ 0.957 (just picking Negative every time)
# and Kappa = 0 (no agreement beyond chance)
ref_lines <- data.frame(
  Metric = c("Accuracy", "Cohen's Kappa"),
  yint   = c(0.957, 0),
  label  = c("Majority-class baseline (95.7%)", "Kappa = 0 (chance)")
)

plot2 <- ggplot(metrics_df, aes(x = API, y = Value, fill = API)) +
  geom_col(width = 0.55, show.legend = FALSE) +
  geom_text(
    aes(label = ifelse(Metric == "Accuracy",
                       paste0(round(Value * 100, 1), "%"),
                       round(Value, 3))),
    vjust    = -0.5,
    fontface = "bold",
    size     = 4.5
  ) +
  geom_hline(
    data     = ref_lines,
    aes(yintercept = yint, linetype = label),
    colour   = "#e74c3c",
    linewidth = 0.8
  ) +
  scale_fill_manual(values = API_COLOURS) +
  scale_linetype_manual(
    name   = NULL,
    values = c("dashed", "dotted")
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.15))
  ) +
  facet_wrap(~Metric, scales = "free_y") +
  labs(
    title    = "Overall Performance: Accuracy vs Cohen's Kappa",
    subtitle = "Red lines show the majority-class baseline (Accuracy) and chance level (Kappa)",
    x        = NULL,
    y        = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title      = element_text(face = "bold", size = 15, hjust = 0.5),
    plot.subtitle   = element_text(size = 10, hjust = 0.5, colour = "grey40"),
    strip.text      = element_text(face = "bold", size = 13),
    axis.text.x     = element_text(face = "bold", size = 12),
    panel.grid.major.x = element_blank(),
    legend.position = "bottom"
  )

ggsave(paste0(BASE, "plot2_accuracy_kappa.png"),
       plot2, width = 10, height = 5.5, dpi = 180, bg = "white")
cat("Saved: plot2_accuracy_kappa.png\n")


# ── 5. PLOT 3 — Per-class Recall (Sensitivity) by API ────────────────────────
# "Recall" = out of all True Positives / Negatives / Neutrals,
#             what fraction did the API correctly identify?

compute_recall <- function(api_name) {
  col <- paste0("pred_", api_name)
  df  <- merged %>%
    filter(true_label %in% LABELS, !is.na(.data[[col]]), .data[[col]] %in% LABELS)

  y_true <- factor(df$true_label, levels = LABELS)
  y_pred <- factor(df[[col]],     levels = LABELS)
  cm     <- table(Predicted = y_pred, True = y_true)

  data.frame(
    API    = api_name,
    Class  = LABELS,
    Recall = diag(cm) / colSums(cm),
    stringsAsFactors = FALSE
  )
}

recall_df <- bind_rows(lapply(APIS, compute_recall)) %>%
  mutate(
    API   = factor(API,   levels = APIS),
    Class = factor(Class, levels = LABELS)
  )

plot3 <- ggplot(recall_df, aes(x = Class, y = Recall, fill = API)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6) +
  geom_text(
    aes(label = paste0(round(Recall * 100, 1), "%")),
    position = position_dodge(width = 0.7),
    vjust    = -0.4,
    fontface = "bold",
    size     = 3.8
  ) +
  geom_hline(yintercept = 0.5, linetype = "dashed",
             colour = "grey40", linewidth = 0.6) +
  scale_fill_manual(values = API_COLOURS, name = "API") +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, 1.08),
    expand = expansion(mult = c(0, 0))
  ) +
  scale_x_discrete(labels = function(x) paste0(x, "\n(n=", table(merged$true_label)[x], ")")) +
  labs(
    title    = "Per-Class Recall: Which Sentiments Does Each API Actually Detect?",
    subtitle = "Recall = % of truly [Class] comments correctly labelled as [Class]  ·  dashed line = 50%",
    x        = "True Sentiment Class",
    y        = "Recall"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title      = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle   = element_text(size = 10, hjust = 0.5, colour = "grey40"),
    axis.text.x     = element_text(face = "bold", size = 12),
    panel.grid.major.x = element_blank(),
    legend.position = "top"
  )

ggsave(paste0(BASE, "plot3_per_class_recall.png"),
       plot3, width = 10, height = 6, dpi = 180, bg = "white")
cat("Saved: plot3_per_class_recall.png\n")


# ── 6. BONUS — Combined dashboard (all 3 plots stacked) ──────────────────────

dashboard <- plot1 / (plot2 | plot3) +
  plot_annotation(
    title   = "NLP/AI Audit — Indonesian YouTube Comment Sentiment",
    caption = "Gold standard: 1,992 hand-labelled comments (8 excluded: invalid codes 4 & 22)",
    theme   = theme(
      plot.title   = element_text(face = "bold", size = 19, hjust = 0.5),
      plot.caption = element_text(colour = "grey50", size = 9)
    )
  ) +
  plot_layout(heights = c(1.1, 1))

ggsave(paste0(BASE, "plot0_dashboard.png"),
       dashboard, width = 16, height = 13, dpi = 180, bg = "white")
cat("Saved: plot0_dashboard.png  ← the full combined view\n")

cat("\nDone! All 4 files saved to your TO-RE-DO folder.\n")
