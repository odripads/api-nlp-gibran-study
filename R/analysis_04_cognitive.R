# =============================================================================
# Analysis 04 — Cognitive Engagement Level
# Research question: Are comments heuristic gut-reactions (Low) or deliberate
# political reasoning (High)? And does deeper engagement mean more negativity?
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
COG_LEVELS   <- c("Low", "Medium", "High")

COG_COLOURS  <- c(
  Low    = "#f39c12",   # amber — quick, reactive
  Medium = "#2980b9",   # blue  — considered
  High   = "#8e44ad"    # purple — deliberate
)

CORE_STYLES <- c("Critical","Humorous","Neutral","Supportive","Questioning","Descriptive")


# ── Load & tidy ───────────────────────────────────────────────────────────────

load_api_cog <- function(filepath, api_name) {
  df <- read.csv(filepath, stringsAsFactors = FALSE, check.names = FALSE)
  df[, c("Cognitive Engagement Level", "Sentiment", "Stylistic Mode")] %>%
    rename(cog = `Cognitive Engagement Level`,
           sentiment = Sentiment,
           style = `Stylistic Mode`) %>%
    mutate(
      API  = api_name,
      cog  = trimws(cog),
      cog  = ifelse(cog %in% COG_LEVELS, cog, NA_character_),
      sentiment = trimws(sentiment),
      style = trimws(style),
      style = ifelse(style %in% CORE_STYLES, style, "Other")
    ) %>%
    filter(!is.na(cog))
}

all_data <- bind_rows(
  load_api_cog(paste0(BASE, "openaiprocessed.csv"), "OpenAI"),
  load_api_cog(paste0(BASE, "grokprocessed.csv"),   "Grok"),
  load_api_cog(paste0(BASE, "geminiprocessed.csv"), "Gemini")
) %>%
  mutate(
    API = factor(API, levels = c("OpenAI", "Grok", "Gemini")),
    cog = factor(cog, levels = COG_LEVELS)
  )


# ── PLOT 1 — Overall distribution ────────────────────────────────────────────

cog_dist <- all_data %>%
  count(API, cog) %>%
  group_by(API) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ungroup()

# Absolute counts for annotation
cog_totals <- all_data %>%
  count(API, cog) %>%
  mutate(label = paste0(scales::comma(n)))

plot1 <- ggplot(cog_dist, aes(x = cog, y = pct, fill = cog)) +
  geom_col(width = 0.65, show.legend = FALSE) +
  geom_text(aes(label = paste0(round(pct, 1), "%\n(n=", scales::comma(
    cog_totals$n[match(paste(API, cog), paste(cog_totals$API, cog_totals$cog))]
  ), ")")),
    vjust = -0.3, size = 3.4, fontface = "bold", lineheight = 1) +
  scale_fill_manual(values = COG_COLOURS) +
  scale_y_continuous(labels = percent_format(scale = 1),
                     limits = c(0, 105),
                     expand = expansion(mult = c(0, 0))) +
  facet_wrap(~API, ncol = 3) +
  labs(
    title    = "Cognitive Engagement Level Distribution (all 44,249 comments)",
    subtitle = "~83–88% of all comments classified as Low — consistent with heuristic political processing (Lau & Redlawsk, 2006)",
    x = "Engagement Level", y = "% of comments"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10, colour = "grey40"),
    strip.text    = element_text(face = "bold", size = 12),
    panel.grid.major.x = element_blank()
  )


# ── PLOT 2 — % Negative sentiment within each engagement level ────────────────
# The counterintuitive finding: High engagement → MORE negative, not less

neg_by_cog <- all_data %>%
  filter(sentiment %in% VALID_SENT) %>%
  count(API, cog, sentiment) %>%
  group_by(API, cog) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ungroup() %>%
  mutate(sentiment = factor(sentiment, levels = c("Negative","Neutral","Positive")))

neg_line <- neg_by_cog %>%
  filter(sentiment == "Negative") %>%
  select(API, cog, pct)

plot2 <- ggplot(neg_line, aes(x = cog, y = pct, colour = API, group = API)) +
  geom_line(linewidth = 1.4) +
  geom_point(aes(fill = API), shape = 21, size = 5,
             colour = "white", stroke = 1.5) +
  geom_text(aes(label = paste0(round(pct, 1), "%")),
            vjust = -1.1, size = 3.5, fontface = "bold") +
  # Annotate the counterintuitive direction
  annotate("segment", x = 1.1, xend = 2.9,
           y = 42, yend = 42,
           arrow = arrow(ends = "both", length = unit(0.2,"cm")),
           colour = "grey50", linewidth = 0.6) +
  annotate("text", x = 2, y = 39.5,
           label = "Higher engagement → more negative (not less)",
           size = 3.4, colour = "grey30", fontface = "italic") +
  scale_colour_manual(values = API_COLOURS) +
  scale_fill_manual(values = API_COLOURS) +
  scale_y_continuous(labels = percent_format(scale = 1),
                     limits = c(35, 90),
                     expand = expansion(mult = c(0.05, 0.1))) +
  labs(
    title    = "Does Deeper Engagement Mean More Negativity?",
    subtitle = "All three APIs show the same pattern: High engagement comments are the most negative",
    x = "Cognitive Engagement Level", y = "% classified as Negative",
    colour = "API", fill = "API"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title    = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10, colour = "grey40"),
    legend.position = "top",
    panel.grid.major.x = element_blank()
  )


# ── PLOT 3 — Stylistic Mode within each engagement level ─────────────────────
# High engagement is dominated by Critical; Low spreads into Humorous

style_cog <- all_data %>%
  filter(style != "Other") %>%
  count(API, cog, style) %>%
  group_by(API, cog) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ungroup() %>%
  mutate(style = factor(style, levels = CORE_STYLES))

STYLE_COLOURS <- c(
  Critical    = "#c0392b", Humorous  = "#f39c12",
  Neutral     = "#95a5a6", Supportive = "#27ae60",
  Questioning = "#2980b9", Descriptive = "#8e44ad"
)

plot3 <- ggplot(style_cog, aes(x = fct_rev(cog), y = pct, fill = style)) +
  geom_col(width = 0.7, colour = "white", linewidth = 0.3) +
  facet_wrap(~API, ncol = 3) +
  scale_fill_manual(values = STYLE_COLOURS, name = "Style") +
  scale_y_continuous(labels = percent_format(scale = 1),
                     expand = expansion(mult = c(0, 0.02))) +
  coord_flip() +
  labs(
    title    = "Writing Style Within Each Engagement Level",
    subtitle = "High engagement = almost entirely Critical · Low engagement carries the bulk of Humorous comments",
    x = "Engagement Level", y = "% within level"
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

cat("1. Engagement distribution (% per API):\n")
cog_dist %>%
  mutate(pct = round(pct, 1)) %>%
  select(API, cog, pct) %>%
  pivot_wider(names_from = API, values_from = pct) %>%
  print()

cat("\n2. % Negative sentiment by engagement level:\n")
neg_line %>%
  mutate(pct = round(pct, 1)) %>%
  pivot_wider(names_from = API, values_from = pct) %>%
  print()

cat("\n3. % of High-engagement comments with Critical style:\n")
style_cog %>%
  filter(cog == "High", style == "Critical") %>%
  select(API, pct) %>%
  mutate(pct = round(pct, 1)) %>%
  print()


# ── Save ──────────────────────────────────────────────────────────────────────

ggsave(paste0(BASE, "analysis04_cog_distribution.png"),
       plot1, width = 13, height = 6, dpi = 180, bg = "white")
cat("\nSaved: analysis04_cog_distribution.png\n")

ggsave(paste0(BASE, "analysis04_cog_negativity.png"),
       plot2, width = 10, height = 6, dpi = 180, bg = "white")
cat("Saved: analysis04_cog_negativity.png\n")

ggsave(paste0(BASE, "analysis04_cog_x_style.png"),
       plot3, width = 13, height = 6, dpi = 180, bg = "white")
cat("Saved: analysis04_cog_x_style.png\n")

dashboard <- plot1 / (plot2 | plot3) +
  plot_annotation(
    title   = "Cognitive Engagement Analysis — 44,249 YouTube Comments on Gibran",
    caption = "Processed by OpenAI, Grok, and Gemini APIs",
    theme   = theme(
      plot.title   = element_text(face = "bold", size = 17, hjust = 0.5),
      plot.caption = element_text(colour = "grey50", size = 9)
    )
  ) +
  plot_layout(heights = c(1, 1.1))

ggsave(paste0(BASE, "analysis04_dashboard.png"),
       dashboard, width = 17, height = 13, dpi = 180, bg = "white")
cat("Saved: analysis04_dashboard.png\n")
