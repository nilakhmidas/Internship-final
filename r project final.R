# ── 0. DEPENDENCIES ────────────────────────────────────────────────────────────
required_packages <- c("MASS", "readxl")
invisible(lapply(required_packages, function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg, quiet = TRUE)
  library(pkg, character.only = TRUE)
}))


# ── 1. LOAD DATASET ────────────────────────────────────────────────────────────
# ► Change this path to wherever your .xlsx file lives
FILE_PATH <- "C:/Users/Pinaki/Desktop/final datasheet.xlsx" # <── EDIT THIS LINE

if (!file.exists(FILE_PATH)) {
  stop(paste0(
    "\n[ERROR] File not found: '", FILE_PATH, "'\n",
    "Please set FILE_PATH to the correct path of your .xlsx file.\n"
  ))
}

raw <- readxl::read_excel(FILE_PATH)
cat("✔ Loaded", nrow(raw), "rows and", ncol(raw), "columns from:", FILE_PATH, "\n")


# ── 2. VALIDATE & RENAME COLUMNS ───────────────────────────────────────────────
# Strip accidental leading/trailing whitespace from column names
names(raw) <- trimws(names(raw))

required_cols <- c(
  "Post_ID", "Media_Type", "Is_Trending_Audio",
  "Caption_Length", "Hash_Tag_Count",
  "Raw_Engagement", "Log_Engagement", "Virality_Class"
)

missing_cols <- setdiff(required_cols, names(raw))
if (length(missing_cols) > 0) {
  stop(paste0(
    "\n[ERROR] The following expected columns are missing from your file:\n  ",
    paste(missing_cols, collapse = ", "), "\n",
    "Found columns: ", paste(names(raw), collapse = ", "), "\n"
  ))
}

# Work with a clean copy using only the required columns
df <- raw[, required_cols]


# ── 3. TYPE COERCION ───────────────────────────────────────────────────────────
# Media_Type → factor (reference level = "Carousel" if present, else first level)
df$Media_Type <- factor(df$Media_Type)
if ("Carousel" %in% levels(df$Media_Type)) {
  df$Media_Type <- relevel(df$Media_Type, ref = "Carousel")
}

# Is_Trending_Audio → factor (0 / 1)
df$Is_Trending_Audio <- factor(as.integer(df$Is_Trending_Audio))

# Numeric columns
df$Caption_Length   <- as.numeric(df$Caption_Length)
df$Hash_Tag_Count   <- as.numeric(df$Hash_Tag_Count)
df$Raw_Engagement   <- as.numeric(df$Raw_Engagement)
df$Log_Engagement   <- as.numeric(df$Log_Engagement)

# Virality_Class → binary integer (top class = 1, everything else = 0)
# Handles two common encodings:
#   • "Viral" / "Non-Viral"  (string)
#   • 1 / 0                  (numeric)
if (is.character(df$Virality_Class) || is.factor(df$Virality_Class)) {
  vc_lower <- tolower(as.character(df$Virality_Class))
  df$Viral_Status <- as.integer(grepl("viral$|^1$|^yes$|^true$", vc_lower))
  cat(sprintf(
    "ℹ Virality_Class encoded as binary: '%s' → 1, others → 0\n",
    paste(unique(df$Virality_Class[df$Viral_Status == 1]), collapse = "', '")
  ))
} else {
  df$Viral_Status <- as.integer(df$Virality_Class)
}


# ── 4. HELPER: PRETTY SECTION HEADER ───────────────────────────────────────────
section <- function(title) {
  cat("\n", strrep("─", 60), "\n", sep = "")
  cat("  ", title, "\n", sep = "")
  cat(strrep("─", 60), "\n", sep = "")
}


# ── 5. DESCRIPTIVE STATISTICS ──────────────────────────────────────────────────
section("SECTION 1 · DESCRIPTIVE STATISTICS")

viral_rate       <- mean(df$Viral_Status, na.rm = TRUE) * 100
p90_threshold    <- quantile(df$Raw_Engagement, 0.90, na.rm = TRUE)

cat(sprintf("Total posts:                  %d\n",    nrow(df)))
cat(sprintf("Viral posts (Virality_Class): %d (%.1f%%)\n",
            sum(df$Viral_Status), viral_rate))
cat(sprintf("p90 Raw_Engagement threshold: %s\n",
            format(round(p90_threshold), big.mark = ",")))

# Per Media_Type group summary
group_summary <- do.call(rbind, lapply(
  split(df, df$Media_Type),
  function(d) data.frame(
    N               = nrow(d),
    Median_Eng      = median(d$Raw_Engagement, na.rm = TRUE),
    Mean_Eng        = round(mean(d$Raw_Engagement, na.rm = TRUE)),
    Viral_Share_Pct = round(mean(d$Viral_Status,    na.rm = TRUE) * 100, 1)
  )
))

cat("\nEngagement by Media Type:\n")
print(group_summary)

# Caption & hashtag overview
cat("\nCaption length summary:\n")
print(summary(df$Caption_Length))
cat("\nHashtag count summary:\n")
print(summary(df$Hash_Tag_Count))


# ── 6. MODEL A: LOGISTIC REGRESSION ────────────────────────────────────────────
section("SECTION 2 · LOGISTIC REGRESSION — Viral Probability")

logit_model <- glm(
  Viral_Status ~ Media_Type + Is_Trending_Audio + Caption_Length + Hash_Tag_Count,
  data   = df,
  family = binomial(link = "logit")
)

or_table <- cbind(
  Odds_Ratio  = exp(coef(logit_model)),
  exp(confint.default(logit_model))
)
colnames(or_table)[2:3] <- c("CI_Lower_95", "CI_Upper_95")

cat("Dependent variable: Viral_Status (1 = viral)\n\n")
print(round(or_table, 4))

mcfadden_r2 <- 1 - (logit_model$deviance / logit_model$null.deviance)
cat(sprintf(
  "\nModel fit — AIC: %.2f | Null deviance: %.2f | Residual deviance: %.2f\n",
  AIC(logit_model), logit_model$null.deviance, logit_model$deviance
))
cat(sprintf("McFadden's pseudo-R²: %.4f\n", mcfadden_r2))


# ── 7. MODEL B: NEGATIVE BINOMIAL REGRESSION ───────────────────────────────────
section("SECTION 3 · NEGATIVE BINOMIAL REGRESSION — Raw Engagement Count")

nb_model <- MASS::glm.nb(
  Raw_Engagement ~ Media_Type + Is_Trending_Audio + Caption_Length + Hash_Tag_Count,
  data = df
)

nb_summary <- summary(nb_model)
cat("Dependent variable: Raw_Engagement (count)\n\n")
print(round(nb_summary$coefficients, 4))

irr_table <- cbind(
  IRR = exp(coef(nb_model)),
  exp(confint.default(nb_model))
)
colnames(irr_table)[2:3] <- c("CI_Lower_95", "CI_Upper_95")

cat("\nIncidence Rate Ratios (exp(coef)):\n")
print(round(irr_table, 4))
cat(sprintf(
  "\nModel fit — AIC: %.2f | Theta (dispersion): %.4f\n",
  AIC(nb_model), nb_model$theta
))


# ── 8. CROSS-MODEL SUMMARY ─────────────────────────────────────────────────────
section("SECTION 4 · MODEL COMPARISON SUMMARY")

comparison <- data.frame(
  Model      = c("Logistic Regression", "Negative Binomial"),
  Outcome    = c("Viral_Status (binary)", "Raw_Engagement (count)"),
  Predictors = rep("Media_Type + Is_Trending_Audio + Caption_Length + Hash_Tag_Count", 2),
  AIC        = round(c(AIC(logit_model), AIC(nb_model)), 2),
  Key_Metric = c(
    sprintf("McFadden R² = %.4f", mcfadden_r2),
    sprintf("Theta = %.4f",       nb_model$theta)
  )
)
print(comparison, row.names = FALSE)
cat(strrep("─", 60), "\n")
cat("✔ Analysis complete.\n")


