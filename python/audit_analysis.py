"""
NLP/AI Audit: OpenAI vs Grok vs Gemini vs Human Labels
Metrics: Accuracy, Confusion Matrix, Cohen's Kappa

Outputs (written to same directory):
  audit_summary.csv        — one row per API with accuracy + kappa
  audit_merged.csv         — all 2000 rows with true label + each API prediction
  audit_confusion_<api>.csv — confusion matrix per API
"""

import pandas as pd
from sklearn.metrics import (
    accuracy_score,
    confusion_matrix,
    cohen_kappa_score,
    classification_report,
)

BASE = "/Users/odripads/Desktop/SEMESTER 4/Kuantitatif - R/TO-RE-DO/"

# ── 1. Load ground truth ──────────────────────────────────────────────────────

manual = pd.read_csv(BASE + "manual2000.csv", sep=";", header=1, dtype=str)
manual["author"]       = manual["author"].str.strip()
manual["comment_text"] = manual["comment_text"].str.strip()
manual["publishedAt"]  = manual["publishedAt"].str.strip()
manual["key"]          = manual["author"] + "||" + manual["comment_text"] + "||" + manual["publishedAt"]

# Map numeric codes → canonical labels; drop rows with invalid codes (4, 22, etc.)
CODE_MAP = {"1": "Positive", "2": "Negative", "3": "Neutral"}
manual["true_label"] = manual["Sentiment"].str.strip().map(CODE_MAP)

n_invalid_manual = manual["true_label"].isna().sum()
manual = manual.dropna(subset=["true_label"]).reset_index(drop=True)
print(f"Ground truth: {len(manual)} valid rows  ({n_invalid_manual} dropped — unmapped codes)\n")

# ── 2. API file configs ───────────────────────────────────────────────────────

API_FILES = {
    "OpenAI": BASE + "openaiprocessed.csv",
    "Grok":   BASE + "grokprocessed.csv",
    "Gemini": BASE + "geminiprocessed.csv",
}
VALID_API_LABELS = {"Positive", "Negative", "Neutral"}
LABEL_ORDER      = ["Positive", "Negative", "Neutral"]

# ── 3. Evaluate each API ──────────────────────────────────────────────────────

for api_name, filepath in API_FILES.items():
    print("=" * 60)
    print(f"  {api_name}")
    print("=" * 60)

    api = pd.read_csv(filepath, dtype=str)
    api["author"]       = api["author"].str.strip()
    api["comment_text"] = api["comment_text"].str.strip()
    api["publishedAt"]  = api["publishedAt"].str.strip()
    api["key"]          = api["author"] + "||" + api["comment_text"] + "||" + api["publishedAt"]

    # Deduplicate on composite key (same comment can appear once in the 44k dataset)
    api = api.drop_duplicates(subset="key", keep="first")

    # Keep only the columns we need, then merge
    api_slim = api[["key", "Sentiment"]].rename(columns={"Sentiment": "pred_label"})
    api_slim["pred_label"] = api_slim["pred_label"].str.strip()

    merged = manual[["key", "true_label"]].merge(api_slim, on="key", how="left")

    n_unmatched = merged["pred_label"].isna().sum()
    n_invalid   = (~merged["pred_label"].isin(VALID_API_LABELS) & merged["pred_label"].notna()).sum()

    merged_valid = merged[merged["pred_label"].isin(VALID_API_LABELS)].copy()

    print(f"  Rows matched from 44k dataset : {len(merged) - n_unmatched} / {len(manual)}")
    print(f"  Rows unmatched (key not found): {n_unmatched}")
    print(f"  Rows with non-standard label  : {n_invalid}")
    print(f"  Rows used in evaluation       : {len(merged_valid)}")
    print()

    y_true = merged_valid["true_label"].tolist()
    y_pred = merged_valid["pred_label"].tolist()

    acc   = accuracy_score(y_true, y_pred)
    kappa = cohen_kappa_score(y_true, y_pred)
    cm    = confusion_matrix(y_true, y_pred, labels=LABEL_ORDER)

    print(f"  Overall Accuracy : {acc:.4f}  ({acc*100:.2f}%)")
    print(f"  Cohen's Kappa    : {kappa:.4f}")
    print()

    # Confusion matrix
    cm_df = pd.DataFrame(cm, index=LABEL_ORDER, columns=LABEL_ORDER)
    cm_df.index.name   = "True \\ Pred"
    cm_df.columns.name = None
    print("  Confusion Matrix (rows=True, cols=Predicted):")
    print(cm_df.to_string())
    print()

    # Per-class precision / recall / F1
    print("  Classification Report:")
    report = classification_report(
        y_true, y_pred,
        labels=LABEL_ORDER,
        target_names=LABEL_ORDER,
        zero_division=0,
    )
    for line in report.splitlines():
        print("  " + line)
    print()

# ── 4. Summary table + CSV exports ───────────────────────────────────────────

print("=" * 60)
print("  SUMMARY")
print("=" * 60)

summary_rows = []
merged_all   = manual[["key", "author", "comment_text", "true_label"]].copy()

for api_name, filepath in API_FILES.items():
    api = pd.read_csv(filepath, dtype=str)
    api["author"]       = api["author"].str.strip()
    api["comment_text"] = api["comment_text"].str.strip()
    api["publishedAt"]  = api["publishedAt"].str.strip()
    api["key"]          = api["author"] + "||" + api["comment_text"] + "||" + api["publishedAt"]
    api = api.drop_duplicates(subset="key", keep="first")
    api["pred_label"] = api["Sentiment"].str.strip()

    col_name = f"pred_{api_name}"
    merged = manual[["key", "true_label"]].merge(
        api[["key", "pred_label"]].rename(columns={"pred_label": col_name}),
        on="key", how="left",
    )
    merged_all = merged_all.merge(merged[["key", col_name]], on="key", how="left")

    merged_valid = merged[merged[col_name].isin(VALID_API_LABELS)]
    y_true = merged_valid["true_label"].tolist()
    y_pred = merged_valid[col_name].tolist()

    acc   = accuracy_score(y_true, y_pred)
    kappa = cohen_kappa_score(y_true, y_pred)

    summary_rows.append({
        "API":                 api_name,
        "N_evaluated":         len(merged_valid),
        "N_unmatched_or_invalid": len(manual) - len(merged_valid),
        "Accuracy":            round(acc, 4),
        "Accuracy_pct":        f"{acc*100:.2f}%",
        "Cohens_Kappa":        round(kappa, 4),
    })

    # Per-API confusion matrix CSV
    cm = confusion_matrix(y_true, y_pred, labels=LABEL_ORDER)
    cm_df = pd.DataFrame(cm, index=LABEL_ORDER, columns=LABEL_ORDER)
    cm_df.index.name = "True_Predicted"
    cm_df.to_csv(BASE + f"audit_confusion_{api_name}.csv")

summary_df = pd.DataFrame(summary_rows)
print(summary_df[["API", "N_evaluated", "Accuracy_pct", "Cohens_Kappa"]].to_string(index=False))
print()

# Save CSVs
summary_df.to_csv(BASE + "audit_summary.csv", index=False)
merged_all.drop(columns=["key"]).to_csv(BASE + "audit_merged.csv", index=False)
print("Saved: audit_summary.csv, audit_merged.csv, audit_confusion_<API>.csv")
print()

# ── 5. Class imbalance note ───────────────────────────────────────────────────
dist = manual["true_label"].value_counts()
print("NOTE — Ground truth class distribution:")
for lbl in LABEL_ORDER:
    n = dist.get(lbl, 0)
    print(f"  {lbl:10s}: {n:4d}  ({n/len(manual)*100:.1f}%)")
print("  The dataset is heavily skewed toward Negative.")
print("  Accuracy alone is misleading; check Kappa and per-class F1.")
