# =============================================================================
# Analysis 01 — Stylistic Mode
# Research question: How do the three APIs classify the *writing style* of
# 44,249 comments, and what does this reveal about why LLMs miss negativity?
# =============================================================================
# HOW TO RUN:
#   Session → Set Working Directory → To Source File Location
#   Cmd+Shift+Enter
# =============================================================================

needed <- c("ggplot2", "dplyr", "tidyr", "patchwork", "scales", "forcats")
for (pkg in needed) {
  if (!requireNamespace(pkg, quietly = TRUE))
    install.packages(pkg, repos = "https://cloud.r-project.org")
}

library(ggplot2)
library(dplyr)
library(tidyr)
library(patchwork)
library(scales)
library(forcats)


# ── Settings ──────────────────────────────────────────────────────────────────

BASE         <- "/Users/odripads/Desktop/SEMESTER 4/Kuantitatif - R/TO-RE-DO/"
API_COLOURS  <- c(OpenAI = "#10A37F", Grok = "#1DA1F2", Gemini = "#4285F4")

# Keep only the 6 styles that appear meaningfully across all three APIs
CORE_STYLES  <- c("Critical", "Humorous", "Neutral",
                  "Supportive", "Questioning", "Descriptive")
VALID_SENT   <- c("Negative", "Neutral", "Positive")

# Sentiment colours (red = negative, green = positive, blue = neutral)
SENT_COLOURS <- c(Negative = "#e74c3c", Neutral = "#3498db", Positive = "#2ecc71")


# ── Load & tidy all three API files ───────────────────────────────────────────

load_api_style <- function(filepath, api_name) {
  df <- read.csv(filepath, stringsAsFactors = FALSE, check.names = FALSE)
  df[, c("author", "comment_text", "publishedAt",
         "Stylistic Mode", "Sentiment")] %>%
    rename(style = `Stylistic Mode`, sentiment = Sentiment) %>%
    mutate(
      API     = api_name,
      style   = trimws(style),
      sentiment = trimws(sentiment),
      style   = ifelse(style %in% CORE_STYLES, style, "Other")
    ) %>%
    filter(!is.na(style), style != "Other", style != "")
}

all_data <- bind_rows(
  load_api_style(paste0(BASE, "openaiprocessed.csv"),  "OpenAI"),
  load_api_style(paste0(BASE, "grokprocessed.csv"),    "Grok"),
  load_api_style(paste0(BASE, "geminiprocessed.csv"),  "Gemini")
) %>%
  mutate(API = factor(API, levels = c("OpenAI", "Grok", "Gemini")))

cat("Rows loaded per API:\n")
print(table(all_data$API))
cat("\n")


# ── PLOT 1 — Overall Stylistic Mode distribution (% of all comments) ──────────

style_dist <- all_data %>%
  count(API, style) %>%
  group_by(API) %>%
  mutate(
    pct   = n / sum(n) * 100,
    style = fct_reorder(style, pct, .fun = mean)
  ) %>%
  ungroup()

plot1 <- ggplot(style_dist, aes(x = style, y = pct, fill = API)) +
  geom_col(position = position_dodge(width = 0.72), width = 0.65) +
  geom_text(
    aes(label = paste0(round(pct, 1), "%")),
    position = position_dodge(width = 0.72),
    hjust    = -0.1,
    size     = 3.3,
    fontface = "bold"
  ) +
  scale_fill_manual(values = API_COLOURS) +
  scale_y_continuous(
    labels = percent_format(scale = 1),
    limits = c(0, 62),
    expand = expansion(mult = c(0, 0))
  ) +
  coord_flip() +
  labs(
    title    = "How Do APIs Classify Writing Style? (all 44,249 comments)",
    subtitle = "Critical and Humorous dominate — together accounting for ~60–70% of all comments",
    x        = NULL,
    y        = "% of all comments",
    fill     = "API"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title       = element_text(face = "bold", size = 14, hjust = 0),
    plot.subtitle    = element_text(size = 10, colour = "grey40"),
    legend.position  = "top",
    panel.grid.major.y = element_blank()
  )


# ── PLOT 2 — Sentiment breakdown WITHIN each Stylistic Mode ───────────────────
# Key question: when a comment is Humorous, does the API see it as Negative?

cross <- all_data %>%
  filter(sentiment %in% VALID_SENT) %>%
  count(API, style, sentiment) %>%
  group_by(API, style) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ungroup() %>%
  mutate(
    sentiment = factor(sentiment, levels = c("Negative", "Neutral", "Positive")),
    style     = factor(style,     levels = CORE_STYLES)
  )

plot2 <- ggplot(cross, aes(x = style, y = pct, fill = sentiment)) +
  geom_col(width = 0.75, colour = "white", linewidth = 0.3) +
  geom_hline(yintercept = 50, linetype = "dashed",
             colour = "white", linewidth = 0.5) +
  facet_wrap(~API, ncol = 3) +
  scale_fill_manual(values = SENT_COLOURS, name = "Sentiment") +
  scale_y_continuous(
    labels = percent_format(scale = 1),
    expand = expansion(mult = c(0, 0.02))
  ) +
  coord_flip() +
  labs(
    title    = "Sentiment Within Each Writing Style",
    subtitle = "Each bar = 100% of comments in that style. Red = Negative, Blue = Neutral, Green = Positive",
    x        = NULL,
    y        = "% within style"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title      = element_text(face = "bold", size = 14),
    plot.subtitle   = element_text(size = 10, colour = "grey40"),
    strip.text      = element_text(face = "bold", size = 12),
    legend.position = "top",
    panel.grid.major.y = element_blank()
  )


# ── PLOT 3 — The "Humour Blindness" spotlight ─────────────────────────────────
# Focuses on Humorous comments only: what % does each API label Negative?
# Compared against the human baseline (95.7% of all comments are Negative)

humour_neg <- all_data %>%
  filter(style == "Humorous", sentiment %in% VALID_SENT) %>%
  count(API, sentiment) %>%
  group_by(API) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ungroup() %>%
  mutate(sentiment = factor(sentiment, levels = c("Negative", "Neutral", "Positive")))

# Total humorous comment counts per API (for subtitle)
humour_n <- all_data %>%
  filter(style == "Humorous") %>%
  count(API) %>%
  mutate(label = paste0(API, "\n(n=", scales::comma(n), ")")) %>%
  select(API, label)

humour_neg <- humour_neg %>%
  left_join(humour_n, by = "API") %>%
  mutate(label = factor(label, levels = humour_n$label))

plot3 <- ggplot(humour_neg, aes(x = label, y = pct, fill = sentiment)) +
  geom_col(width = 0.6, colour = "white", linewidth = 0.4) +
  # Human baseline: 95.7% of all comments are Negative
  geom_hline(
    yintercept = 95.7,
    linetype   = "dotted",
    colour     = "#e74c3c",
    linewidth  = 1
  ) +
  annotate(
    "text", x = 3.45, y = 96.5,
    label    = "Human baseline: 95.7% Negative",
    colour   = "#e74c3c",
    size     = 3.5,
    fontface = "italic",
    hjust    = 1
  ) +
  scale_fill_manual(values = SENT_COLOURS, name = "Sentiment") +
  scale_y_continuous(
    labels = percent_format(scale = 1),
    limits = c(0, 102),
    expand = expansion(mult = c(0, 0))
  ) +
  labs(
    title    = "\"Humour Blindness\": How APIs Classify Humorous Comments",
    subtitle = "Humorous comments are mostly Negative by human judgment (95.7% baseline),\nbut APIs route most of them to Neutral or Positive",
    x        = NULL,
    y        = "% of Humorous comments"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title      = element_text(face = "bold", size = 14),
    plot.subtitle   = element_text(size = 10, colour = "grey40"),
    legend.position = "top",
    panel.grid.major.x = element_blank()
  )


# ── PLOT 4 — Print key numbers to console ─────────────────────────────────────

cat("=== KEY NUMBERS FOR YOUR PAPER ===\n\n")

cat("1. Stylistic Mode distribution (% of all comments):\n")
style_dist %>%
  select(API, style, pct) %>%
  pivot_wider(names_from = API, values_from = pct, values_fill = 0) %>%
  mutate(across(where(is.numeric), ~ round(.x, 1))) %>%
  print()

cat("\n2. % of Humorous comments classified as Negative by each API:\n")
humour_neg %>%
  filter(sentiment == "Negative") %>%
  select(API, pct) %>%
  mutate(pct = round(pct, 1)) %>%
  mutate(gap_from_baseline = round(95.7 - pct, 1)) %>%
  print()

cat("\n3. % of Critical comments classified as Negative by each API:\n")
cross %>%
  filter(style == "Critical", sentiment == "Negative") %>%
  select(API, pct) %>%
  mutate(pct = round(pct, 1)) %>%
  print()


# ── Save plots ─────────────────────────────────────────────────────────────────

ggsave(paste0(BASE, "analysis01_style_distribution.png"),
       plot1, width = 11, height = 6, dpi = 180, bg = "white")
cat("\nSaved: analysis01_style_distribution.png\n")

ggsave(paste0(BASE, "analysis01_style_x_sentiment.png"),
       plot2, width = 13, height = 6, dpi = 180, bg = "white")
cat("Saved: analysis01_style_x_sentiment.png\n")

ggsave(paste0(BASE, "analysis01_humour_blindness.png"),
       plot3, width = 9, height = 6, dpi = 180, bg = "white")
cat("Saved: analysis01_humour_blindness.png\n")

# Combined dashboard
dashboard <- (plot1 / plot2) | plot3
dashboard <- dashboard + plot_annotation(
  title   = "Stylistic Mode Analysis — 44,249 YouTube Comments on Gibran",
  caption = "Processed by OpenAI, Grok, and Gemini APIs",
  theme   = theme(
    plot.title   = element_text(face = "bold", size = 17, hjust = 0.5),
    plot.caption = element_text(colour = "grey50", size = 9)
  )
)

ggsave(paste0(BASE, "analysis01_dashboard.png"),
       dashboard, width = 17, height = 13, dpi = 180, bg = "white")
cat("Saved: analysis01_dashboard.png\n")
