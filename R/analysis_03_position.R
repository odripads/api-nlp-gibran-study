# =============================================================================
# Analysis 03 — Position Toward Speaker (Gibran)
# Research question: Is negativity DIRECTED at Gibran personally, or is it
# broader societal critique that happens to appear in his comment section?
# =============================================================================

needed <- c("ggplot2", "dplyr", "tidyr", "patchwork", "scales", "forcats")
for (pkg in needed) {
  if (!requireNamespace(pkg, quietly = TRUE))
    install.packages(pkg, repos = "https://cloud.r-project.org")
}
library(ggplot2); library(dplyr); library(tidyr)
library(patchwork); library(scales); library(forcats)

BASE         <- "/Users/odripads/Desktop/SEMESTER 4/Kuantitatif - R/TO-RE-DO/"
API_COLOURS  <- c(OpenAI = "#10A37F", Grok = "#1DA1F2", Gemini = "#4285F4")
VALID_SENT   <- c("Negative", "Neutral", "Positive")
SENT_COLOURS <- c(Negative = "#e74c3c", Neutral = "#3498db", Positive = "#2ecc71")

POS_LEVELS  <- c("Unfavorable", "Neutral", "Favorable")
POS_COLOURS <- c(Unfavorable = "#e74c3c", Neutral = "#95a5a6", Favorable = "#2ecc71")


# ── Load & harmonise ──────────────────────────────────────────────────────────
# OpenAI uses "Critical" / "Supportive" — map to Unfavorable / Favorable
# Grok & Gemini already use "Unfavorable" / "Favorable"

load_api_pos <- function(filepath, api_name) {
  df <- read.csv(filepath, stringsAsFactors = FALSE, check.names = FALSE)
  df[, c("Position Toward Speaker (Gibran)", "Sentiment")] %>%
    rename(position = `Position Toward Speaker (Gibran)`,
           sentiment = Sentiment) %>%
    mutate(
      API      = api_name,
      position = trimws(position),
      sentiment = trimws(sentiment),
      # Harmonise OpenAI vocabulary to match Grok/Gemini
      position = case_when(
        position == "Critical"   ~ "Unfavorable",
        position == "Supportive" ~ "Favorable",
        position %in% POS_LEVELS ~ position,
        TRUE                     ~ NA_character_
      )
    ) %>%
    filter(!is.na(position), !is.na(sentiment))
}

all_data <- bind_rows(
  load_api_pos(paste0(BASE, "openaiprocessed.csv"), "OpenAI"),
  load_api_pos(paste0(BASE, "grokprocessed.csv"),   "Grok"),
  load_api_pos(paste0(BASE, "geminiprocessed.csv"), "Gemini")
) %>%
  mutate(
    API      = factor(API,      levels = c("OpenAI", "Grok", "Gemini")),
    position = factor(position, levels = POS_LEVELS)
  )


# ── PLOT 1 — Position distribution ───────────────────────────────────────────

pos_dist <- all_data %>%
  count(API, position) %>%
  group_by(API) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ungroup()

plot1 <- ggplot(pos_dist, aes(x = API, y = pct, fill = position)) +
  geom_col(width = 0.6, colour = "white", linewidth = 0.4) +
  geom_text(
    aes(label = paste0(round(pct, 1), "%")),
    position = position_stack(vjust = 0.5),
    fontface = "bold", size = 4.2, colour = "white"
  ) +
  scale_fill_manual(values = POS_COLOURS, name = "Position") +
  scale_y_continuous(labels = percent_format(scale = 1),
                     expand = expansion(mult = c(0, 0.02))) +
  labs(
    title    = "Overall Position Toward Gibran (all 44,249 comments)",
    subtitle = "After harmonising OpenAI's 'Critical/Supportive' to 'Unfavorable/Favorable'",
    x = NULL, y = "% of comments"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title    = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10, colour = "grey40"),
    legend.position  = "top",
    panel.grid.major.x = element_blank()
  )


# ── PLOT 2 — Sentiment vs Position gap ───────────────────────────────────────
# Key question: is % Unfavorable-toward-Gibran == % Negative-sentiment?
# If not, the gap = criticism that is NOT directed at Gibran personally

neg_sent_pct <- all_data %>%
  filter(sentiment %in% VALID_SENT) %>%
  count(API, sentiment) %>%
  group_by(API) %>%
  mutate(pct = n / sum(n) * 100) %>%
  filter(sentiment == "Negative") %>%
  select(API, pct) %>%
  rename(neg_sentiment = pct)

unfav_pct <- pos_dist %>%
  filter(position == "Unfavorable") %>%
  select(API, pct) %>%
  rename(unfavorable = pct)

gap_data <- neg_sent_pct %>%
  left_join(unfav_pct, by = "API") %>%
  pivot_longer(cols = c(neg_sentiment, unfavorable),
               names_to = "measure", values_to = "pct") %>%
  mutate(
    measure = recode(measure,
      neg_sentiment = "% Negative Sentiment",
      unfavorable   = "% Unfavorable toward Gibran"
    ),
    measure = factor(measure, levels = c("% Negative Sentiment",
                                         "% Unfavorable toward Gibran"))
  )

# Gap labels
gap_labels <- neg_sent_pct %>%
  left_join(unfav_pct, by = "API") %>%
  mutate(gap = round(neg_sentiment - unfavorable, 1),
         label = paste0("Gap: −", gap, " pp"))

plot2 <- ggplot(gap_data, aes(x = measure, y = pct, fill = measure)) +
  geom_col(width = 0.55, show.legend = FALSE) +
  geom_text(aes(label = paste0(round(pct, 1), "%")),
            vjust = -0.4, fontface = "bold", size = 4.2) +
  geom_text(
    data = gap_labels,
    aes(x = 1.5, y = max(gap_data$pct) + 8, label = label, fill = NULL),
    size = 3.8, colour = "#e74c3c", fontface = "bold.italic",
    inherit.aes = FALSE
  ) +
  scale_fill_manual(values = c(
    "% Negative Sentiment"          = "#e74c3c",
    "% Unfavorable toward Gibran"   = "#c0392b"
  )) +
  scale_y_continuous(labels = percent_format(scale = 1),
                     limits = c(0, 85),
                     expand = expansion(mult = c(0, 0))) +
  facet_wrap(~API, ncol = 3) +
  labs(
    title    = "Sentiment vs Targeted Position: Is the Negativity About Gibran?",
    subtitle = "The gap between bars = comments with Negative sentiment NOT directed at Gibran personally",
    x = NULL, y = "% of comments"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10, colour = "grey40"),
    strip.text    = element_text(face = "bold", size = 12),
    axis.text.x   = element_text(size = 9),
    panel.grid.major.x = element_blank()
  )


# ── PLOT 3 — Sentiment within each Position ───────────────────────────────────
# The key insight: even "Neutral toward Gibran" comments contain
# a large chunk of Negative sentiment (broader societal critique)

pos_sent <- all_data %>%
  filter(sentiment %in% VALID_SENT) %>%
  count(API, position, sentiment) %>%
  group_by(API, position) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ungroup() %>%
  mutate(sentiment = factor(sentiment, levels = c("Negative","Neutral","Positive")))

plot3 <- ggplot(pos_sent, aes(x = fct_rev(position), y = pct, fill = sentiment)) +
  geom_col(width = 0.7, colour = "white", linewidth = 0.3) +
  geom_hline(yintercept = 50, linetype = "dashed",
             colour = "white", linewidth = 0.5) +
  facet_wrap(~API, ncol = 3) +
  scale_fill_manual(values = SENT_COLOURS, name = "Sentiment") +
  scale_y_continuous(labels = percent_format(scale = 1),
                     expand = expansion(mult = c(0, 0.02))) +
  coord_flip() +
  labs(
    title    = "Sentiment Within Each Position Category",
    subtitle = "Even 'Neutral toward Gibran' comments carry substantial Negative sentiment — broader societal critique",
    x = NULL, y = "% within position"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10, colour = "grey40"),
    strip.text    = element_text(face = "bold", size = 12),
    legend.position = "top",
    panel.grid.major.y = element_blank()
  )


# ── Console output ─────────────────────────────────────────────────────────────

cat("=== KEY NUMBERS FOR YOUR PAPER ===\n\n")

cat("1. Position distribution (% per API):\n")
pos_dist %>%
  mutate(pct = round(pct, 1)) %>%
  select(API, position, pct) %>%
  pivot_wider(names_from = API, values_from = pct, values_fill = 0) %>%
  print()

cat("\n2. Negative sentiment vs Unfavorable position gap:\n")
gap_labels %>%
  mutate(across(where(is.numeric), round, 1)) %>%
  select(API, neg_sentiment, unfavorable, gap) %>%
  rename(`% Negative Sentiment` = neg_sentiment,
         `% Unfavorable` = unfavorable,
         `Gap (pp)` = gap) %>%
  print()

cat("\n3. % Negative sentiment within 'Neutral toward Gibran' comments:\n")
pos_sent %>%
  filter(position == "Neutral", sentiment == "Negative") %>%
  select(API, pct) %>%
  mutate(pct = round(pct, 1)) %>%
  print()


# ── Save ──────────────────────────────────────────────────────────────────────

ggsave(paste0(BASE, "analysis03_position_distribution.png"),
       plot1, width = 9, height = 6, dpi = 180, bg = "white")
cat("\nSaved: analysis03_position_distribution.png\n")

ggsave(paste0(BASE, "analysis03_sentiment_vs_position.png"),
       plot2, width = 13, height = 6, dpi = 180, bg = "white")
cat("Saved: analysis03_sentiment_vs_position.png\n")

ggsave(paste0(BASE, "analysis03_position_x_sentiment.png"),
       plot3, width = 13, height = 6, dpi = 180, bg = "white")
cat("Saved: analysis03_position_x_sentiment.png\n")

dashboard <- (plot1 | plot3) / plot2 +
  plot_annotation(
    title   = "Position Toward Gibran — 44,249 YouTube Comments",
    caption = "Processed by OpenAI, Grok, and Gemini APIs",
    theme   = theme(
      plot.title   = element_text(face = "bold", size = 17, hjust = 0.5),
      plot.caption = element_text(colour = "grey50", size = 9)
    )
  ) +
  plot_layout(heights = c(1.1, 1))

ggsave(paste0(BASE, "analysis03_dashboard.png"),
       dashboard, width = 17, height = 13, dpi = 180, bg = "white")
cat("Saved: analysis03_dashboard.png\n")
