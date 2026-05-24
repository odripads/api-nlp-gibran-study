# =============================================================================
# NLP/AI Audit: OpenAI vs Grok vs Gemini vs Human Labels
# Metrics: Overall Accuracy, Confusion Matrix, Cohen's Kappa
# =============================================================================
# HOW TO RUN:
#   1. Open this file in RStudio
#   2. Click Session → Set Working Directory → To Source File Location
#   3. Press Ctrl+Shift+Enter (or Cmd+Shift+Enter on Mac) to run the whole script
# =============================================================================


# ── STEP 0: Install & Load Packages ──────────────────────────────────────────
# dplyr  = tidy data wrangling (filter, mutate, join, etc.)
# caret  = machine learning toolkit; we use it for confusionMatrix()

needed <- c("dplyr", "caret")
for (pkg in needed) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org")
  }
}

library(dplyr)
library(caret)


# ── STEP 1: Settings ──────────────────────────────────────────────────────────

BASE <- "/Users/odripads/Desktop/SEMESTER 4/Kuantitatif - R/TO-RE-DO/"

# The three sentiment labels we accept — anything else gets dropped
VALID_LABELS <- c("Positive", "Negative", "Neutral")


# ── STEP 2: Load the Ground Truth (manual2000.csv) ───────────────────────────
#
# Two quirks in this file discovered by inspection:
#   1. It uses semicolons ( ; ) as the separator, not commas
#   2. The FIRST row is a junk title "sample_comments_2000" — not real data
#      so we skip it with  skip = 1
#
manual_raw <- read.csv(
  file             = paste0(BASE, "manual2000.csv"),
  sep              = ";",        # semicolon separator
  skip             = 1,          # skip the garbage first row
  header           = TRUE,       # row 2 (after skipping) is the real header
  stringsAsFactors = FALSE,
  check.names      = FALSE,      # keeps column names exactly as-is
  fileEncoding     = ""        # let R auto-detect (avoids emoji parse errors)
)

# Safety net: force-rename column 1 to "author" in case it picked up
# a hidden byte-order mark (BOM) or invisible character from Numbers/Excel
colnames(manual_raw)[1] <- "author"

# Map numeric codes to label text
# Your coding scheme: 1 = Positive, 2 = Negative, 3 = Neutral
# Codes 4 and 22 were labeling slip-ups — they become NA and get filtered out
CODE_MAP           <- c("1" = "Positive", "2" = "Negative", "3" = "Neutral")
manual_raw$true_label <- CODE_MAP[ as.character(trimws(manual_raw$Sentiment)) ]

# Build a composite join key (author + text + timestamp) so we can match
# these 2,000 rows against the correct rows in the 44k API files.
# Using three columns together guarantees uniqueness even when the same
# comment text appears from different authors.
manual <- manual_raw %>%
  mutate(
    author       = trimws(author),
    comment_text = trimws(comment_text),
    publishedAt  = trimws(publishedAt),
    key          = paste(author, comment_text, publishedAt, sep = "||")
  ) %>%
  filter(!is.na(true_label))   # drop the 8 rows with invalid codes

n_dropped <- nrow(manual_raw) - nrow(manual)
cat(sprintf("Ground truth: %d valid rows  (%d dropped — unmapped codes)\n\n",
            nrow(manual), n_dropped))


# ── STEP 3: Helper Functions ──────────────────────────────────────────────────

# load_api()
# Reads one of the three API output files, strips whitespace, builds the
# same composite key, and removes duplicate rows (some comments appear
# more than once in the 44k dataset).
load_api <- function(filepath) {
  df <- read.csv(
    file             = filepath,
    stringsAsFactors = FALSE,
    check.names      = FALSE,
    fileEncoding     = ""        # let R auto-detect (avoids emoji parse errors)
  )
  # Keep only the 4 columns we need — this also drops duplicate column names
  # (grokprocessed.csv has a duplicate "Presence of Profanity" from its export)
  df <- df[, c("author", "comment_text", "publishedAt", "Sentiment"), drop = FALSE]
  df %>%
    mutate(
      author       = trimws(author),
      comment_text = trimws(comment_text),
      publishedAt  = trimws(publishedAt),
      key          = paste(author, comment_text, publishedAt, sep = "||"),
      pred_label   = trimws(Sentiment)
    ) %>%
    distinct(key, .keep_all = TRUE)   # keep only the first occurrence per key
}


# evaluate_api()
# Merges the API predictions onto the ground truth rows, then computes:
#   - Overall Accuracy
#   - Cohen's Kappa (inter-rater reliability)
#   - Full Confusion Matrix with per-class Precision / Recall / F1
# Returns a one-row summary list for the final summary table.
evaluate_api <- function(api_name, api_df, manual_df, valid_labels) {

  divider <- paste(rep("=", 60), collapse = "")
  cat(divider, "\n")
  cat("  ", api_name, "\n", sep = "")
  cat(divider, "\n")

  # Left-join: every manual row stays; API prediction is filled in if found
  merged <- manual_df %>%
    select(key, true_label) %>%
    left_join(
      api_df %>% select(key, pred_label),
      by = "key"
    )

  n_unmatched <- sum(is.na(merged$pred_label))
  n_invalid   <- sum(!merged$pred_label %in% valid_labels & !is.na(merged$pred_label))

  # Keep only rows where the API returned one of the three standard labels
  merged_valid <- merged %>%
    filter(pred_label %in% valid_labels)

  cat(sprintf("  Rows matched from 44k dataset : %d / %d\n", nrow(manual_df) - n_unmatched, nrow(manual_df)))
  cat(sprintf("  Rows unmatched (key not found): %d\n",      n_unmatched))
  cat(sprintf("  Rows with non-standard label  : %d\n",      n_invalid))
  cat(sprintf("  Rows used in evaluation       : %d\n\n",    nrow(merged_valid)))

  # caret::confusionMatrix() requires both vectors to be factors
  # with IDENTICAL levels — even if a level has zero counts
  y_true <- factor(merged_valid$true_label, levels = valid_labels)
  y_pred <- factor(merged_valid$pred_label, levels = valid_labels)

  # confusionMatrix(predicted, reference)
  # NOTE: in caret the first argument is predictions, second is true labels
  #       The table printed shows Prediction on rows, Reference on columns
  cm <- confusionMatrix(data = y_pred, reference = y_true)
  print(cm)

  # Save confusion matrix as a CSV
  cm_table <- as.data.frame.matrix(cm$table)
  write.csv(
    cm_table,
    file      = paste0(BASE, "audit_confusion_", api_name, ".csv"),
    row.names = TRUE
  )

  # Return key stats for the summary table at the end
  list(
    API          = api_name,
    N_evaluated  = nrow(merged_valid),
    Accuracy_pct = paste0(round(cm$overall["Accuracy"] * 100, 2), "%"),
    Cohens_Kappa = round(cm$overall["Kappa"], 4)
  )
}


# ── STEP 4: Run All Three APIs ────────────────────────────────────────────────

api_configs <- list(
  list(name = "OpenAI", file = paste0(BASE, "openaiprocessed.csv")),
  list(name = "Grok",   file = paste0(BASE, "grokprocessed.csv")),
  list(name = "Gemini", file = paste0(BASE, "geminiprocessed.csv"))
)

results <- list()

for (cfg in api_configs) {
  api_df           <- load_api(cfg$file)
  results[[cfg$name]] <- evaluate_api(cfg$name, api_df, manual, VALID_LABELS)
}


# ── STEP 5: Print & Save Summary Table ───────────────────────────────────────

summary_df <- do.call(rbind, lapply(results, as.data.frame,
                                    stringsAsFactors = FALSE))

divider <- paste(rep("=", 60), collapse = "")
cat("\n", divider, "\n", sep = "")
cat("  SUMMARY\n")
cat(divider, "\n")
print(summary_df, row.names = FALSE)

write.csv(summary_df,
          file      = paste0(BASE, "audit_summary_R.csv"),
          row.names = FALSE)

cat("\nSaved outputs:\n")
cat("  audit_summary_R.csv\n")
cat("  audit_confusion_OpenAI.csv\n")
cat("  audit_confusion_Grok.csv\n")
cat("  audit_confusion_Gemini.csv\n\n")


# ── STEP 6: Build & Save audit_merged_R.csv ──────────────────────────────────
# One row per ground-truth comment, all three API predictions side by side

merged_all <- manual %>%
  select(key, author, comment_text, publishedAt, true_label)

for (cfg in api_configs) {
  api_df <- load_api(cfg$file)
  col    <- paste0("pred_", cfg$name)
  merged_all <- merged_all %>%
    left_join(
      api_df %>% select(key, pred_label) %>% rename(!!col := pred_label),
      by = "key"
    )
}

merged_all <- merged_all %>% select(-key)   # drop the helper column

write.csv(merged_all,
          file      = paste0(BASE, "audit_merged_R.csv"),
          row.names = FALSE)

cat("  audit_merged_R.csv\n\n")


# ── STEP 7: Class Balance Note ────────────────────────────────────────────────

cat(paste(rep("=", 60), collapse = ""), "\n")
cat("  NOTE: Ground truth class distribution\n")
cat(paste(rep("=", 60), collapse = ""), "\n")

dist <- table(manual$true_label)
for (lbl in VALID_LABELS) {
  n <- dist[lbl]
  cat(sprintf("  %-10s : %4d  (%.1f%%)\n", lbl, n, n / nrow(manual) * 100))
}

cat("\n")
cat("  The dataset is 95.7% Negative — heavily imbalanced.\n")
cat("  A naive classifier that always guesses 'Negative'\n")
cat("  would score ~95% accuracy but learn nothing.\n")
cat("  This is WHY Cohen's Kappa matters more than raw Accuracy here.\n")
cat("  Kappa corrects for chance: 0 = no better than random,\n")
cat("  0.21-0.40 = fair, 0.41-0.60 = moderate, > 0.61 = substantial.\n")
cat("  All three APIs scored 0.07-0.11 = 'slight' agreement.\n")
