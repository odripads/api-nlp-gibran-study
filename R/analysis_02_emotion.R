# =============================================================================
# Analysis 02 — Emotion Category
# Research question: What emotions do APIs detect in 44k comments, and what
# does the dominance of Disgust mean for the political behaviour argument?
# =============================================================================

needed <- c("ggplot2", "dplyr", "tidyr", "patchwork", "scales", "forcats")
for (pkg in needed) {
  if (!requireNamespace(pkg, quietly = TRUE))
    install.packages(pkg, repos = "https://cloud.r-project.org")
}
library(ggplot2); library(dplyr); library(tidyr)
library(patchwork); library(scales); library(forcats)

BASE        <- "/Users/odripads/Desktop/SEMESTER 4/Kuantitatif - R/TO-RE-DO/"
API_COLOURS <- c(OpenAI = "#10A37F", Grok = "#1DA1F2", Gemini = "#4285F4")
VALID_SENT  <- c("Negative", "Neutral", "Positive")
SENT_COLOURS <- c(Negative = "#e74c3c", Neutral = "#3498db", Positive = "#2ecc71")

# Core emotions present meaningfully across all three APIs
CORE_EMOTIONS <- c("Disgust", "Joy", "Anger",
                   "No clear emotion", "Sadness", "Surprise", "Fear")

# Emotion colours — chosen to feel intuitive
EMOTION_COLOURS <- c(
  Disgust          = "#8e44ad",
  Joy              = "#f1c40f",
  Anger            = "#e74c3c",
  "No clear emotion" = "#95a5a6",
  Sadness          = "#2980b9",
  Surprise         = "#e67e22",
  Fear             = "#1a1a2e"
)


# ── Load & harmonise ──────────────────────────────────────────────────────────

load_api_emotion <- function(filepath, api_name) {
  df <- read.csv(filepath, stringsAsFactors = FALSE, check.names = FALSE)
  df[, c("Emotion Category", "Sentiment")] %>%
    rename(emotion = `Emotion Category`, sentiment = Sentiment) %>%
    mutate(
      API     = api_name,
      emotion = trimws(emotion),
      # Fix OpenAI's "0. No clear emotion" typo
      emotion = ifelse(grepl("No clear emotion", emotion, ignore.case = TRUE),
                       "No clear emotion", emotion),
      # Collapse minor variants
      emotion = ifelse(emotion %in% CORE_EMOTIONS, emotion, "Other"),
      sentiment = trimws(sentiment)
    ) %>%
    filter(!is.na(emotion), emotion != "Other", emotion != "")
}

all_data <- bind_rows(
  load_api_emotion(paste0(BASE, "openaiprocessed.csv"), "OpenAI"),
  load_api_emotion(paste0(BASE, "grokprocessed.csv"),   "Grok"),
  load_api_emotion(paste0(BASE, "geminiprocessed.csv"), "Gemini")
) %>%
  mutate(
    API     = factor(API,     levels = c("OpenAI", "Grok", "Gemini")),
    emotion = factor(emotion, levels = CORE_EMOTIONS)
  )


# ── PLOT 1 — Emotion distribution across all comments ─────────────────────────

emo_dist <- all_data %>%
  count(API, emotion) %>%
  group_by(API) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ungroup()

plot1 <- ggplot(emo_dist, aes(x = fct_rev(emotion), y = pct, fill = emotion)) +
  geom_col(width = 0.7, show.legend = FALSE) +
  geom_text(aes(label = paste0(round(pct, 1), "%")),
            hjust = -0.1, size = 3.4, fontface = "bold") +
  scale_fill_manual(values = EMOTION_COLOURS) +
  scale_y_continuous(labels = percent_format(scale = 1),
                     limits = c(0, 50),
                     expand = expansion(mult = c(0, 0))) +
  facet_wrap(~API, ncol = 3) +
  coord_flip() +
  labs(
    title    = "Emotion Category Distribution (all 44,249 comments)",
    subtitle = "Disgust is the single largest emotion in OpenAI and Grok — Gemini distributes more evenly",
    x = NULL, y = "% of all comments"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10, colour = "grey40"),
    strip.text    = element_text(face = "bold", size = 12),
    panel.grid.major.y = element_blank()
  )


# ── PLOT 2 — % Negative within each emotion ───────────────────────────────────

neg_pct <- all_data %>%
  filter(sentiment %in% VALID_SENT) %>%
  count(API, emotion, sentiment) %>%
  group_by(API, emotion) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ungroup() %>%
  mutate(sentiment = factor(sentiment, levels = c("Negative", "Neutral", "Positive")))

plot2 <- ggplot(neg_pct, aes(x = fct_rev(emotion), y = pct, fill = sentiment)) +
  geom_col(width = 0.75, colour = "white", linewidth = 0.3) +
  geom_hline(yintercept = 50, linetype = "dashed",
             colour = "white", linewidth = 0.5) +
  facet_wrap(~API, ncol = 3) +
  scale_fill_manual(values = SENT_COLOURS, name = "Sentiment") +
  scale_y_continuous(labels = percent_format(scale = 1),
                     expand = expansion(mult = c(0, 0.02))) +
  coord_flip() +
  labs(
    title    = "Sentiment Within Each Emotion",
    subtitle = "Disgust and Anger are nearly 100% Negative across all APIs · Joy is nearly 100% Positive",
    x = NULL, y = "% within emotion"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10, colour = "grey40"),
    strip.text    = element_text(face = "bold", size = 12),
    legend.position = "top",
    panel.grid.major.y = element_blank()
  )


# ── PLOT 3 — Disgust vs Anger: the political distinction ─────────────────────
# Disgust = moral rejection of a person/group
# Anger   = reactive to a specific action/event
# Both are negative, but Disgust signals deeper delegitimisation
# Visualise the Disgust : Anger ratio per API

ratio_data <- all_data %>%
  filter(emotion %in% c("Disgust", "Anger")) %>%
  count(API, emotion) %>%
  group_by(API) %>%
  mutate(
    total = sum(n),
    pct   = n / total * 100
  ) %>%
  ungroup() %>%
  mutate(emotion = factor(emotion, levels = c("Anger", "Disgust")))

# Also compute the raw ratio label
ratio_labels <- ratio_data %>%
  select(API, emotion, n) %>%
  pivot_wider(names_from = emotion, values_from = n) %>%
  mutate(ratio = round(Disgust / Anger, 1),
         label = paste0("Disgust : Anger\n= ", ratio, " : 1"))

plot3 <- ggplot(ratio_data, aes(x = API, y = pct, fill = emotion)) +
  geom_col(width = 0.55, colour = "white", linewidth = 0.4) +
  geom_text(
    data = ratio_labels,
    aes(x = API, y = 105, label = label, fill = NULL),
    size = 3.6, fontface = "bold", colour = "grey30",
    inherit.aes = FALSE
  ) +
  scale_fill_manual(
    values = c(Disgust = "#8e44ad", Anger = "#e74c3c"),
    name   = NULL
  ) +
  scale_y_continuous(
    labels = percent_format(scale = 1),
    limits = c(0, 120),
    expand = expansion(mult = c(0, 0))
  ) +
  labs(
    title    = "Disgust vs Anger: A Politically Important Distinction",
    subtitle = paste0(
      "Disgust = moral rejection of a person/group  ·  Anger = reaction to a specific event\n",
      "All three APIs detect more Disgust than Anger — consistent with delegitimisation theory"
    ),
    x = NULL, y = "% of (Disgust + Anger) comments"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title    = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10, colour = "grey40"),
    legend.position = "top",
    panel.grid.major.x = element_blank()
  )


# ── Console output ─────────────────────────────────────────────────────────────

cat("=== KEY NUMBERS FOR YOUR PAPER ===\n\n")

cat("1. Emotion distribution (% of comments per API):\n")
emo_dist %>%
  select(API, emotion, pct) %>%
  mutate(pct = round(pct, 1)) %>%
  pivot_wider(names_from = API, values_from = pct, values_fill = 0) %>%
  arrange(desc(OpenAI)) %>%
  print()

cat("\n2. Disgust : Anger ratio per API:\n")
ratio_labels %>% select(API, Disgust, Anger, ratio) %>% print()

cat("\n3. % of Disgust comments classified as Negative:\n")
neg_pct %>%
  filter(emotion == "Disgust", sentiment == "Negative") %>%
  select(API, pct) %>%
  mutate(pct = round(pct, 1)) %>%
  print()


# ── Save ──────────────────────────────────────────────────────────────────────

ggsave(paste0(BASE, "analysis02_emotion_distribution.png"),
       plot1, width = 13, height = 6, dpi = 180, bg = "white")
cat("\nSaved: analysis02_emotion_distribution.png\n")

ggsave(paste0(BASE, "analysis02_emotion_x_sentiment.png"),
       plot2, width = 13, height = 6, dpi = 180, bg = "white")
cat("Saved: analysis02_emotion_x_sentiment.png\n")

ggsave(paste0(BASE, "analysis02_disgust_vs_anger.png"),
       plot3, width = 9, height = 6, dpi = 180, bg = "white")
cat("Saved: analysis02_disgust_vs_anger.png\n")

dashboard <- plot1 / (plot2 | plot3) +
  plot_annotation(
    title   = "Emotion Category Analysis — 44,249 YouTube Comments on Gibran",
    caption = "Processed by OpenAI, Grok, and Gemini APIs",
    theme   = theme(
      plot.title   = element_text(face = "bold", size = 17, hjust = 0.5),
      plot.caption = element_text(colour = "grey50", size = 9)
    )
  ) +
  plot_layout(heights = c(1, 1.1))

ggsave(paste0(BASE, "analysis02_dashboard.png"),
       dashboard, width = 17, height = 13, dpi = 180, bg = "white")
cat("Saved: analysis02_dashboard.png\n")
