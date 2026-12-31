
# ============================================================
# NEXORA V2.0
# Dataset Verification and One-Sample t-Test
# TPQ3783 - Statistical Inference
# ============================================================

# STEP 1: Select the original aquaculture dataset

cat("Please select the original aquaculture CSV file.\n")

file_path <- file.choose()

fish_data <- read.csv(
  file_path,
  stringsAsFactors = FALSE
)

# STEP 2: Validate required columns

required_columns <- c(
  "fish_id",
  "feed_formula",
  "body_weight_g",
  "fork_length_cm",
  "fillet_protein_pct",
  "omega3_mg_g"
)

missing_columns <- setdiff(
  required_columns,
  names(fish_data)
)

if (length(missing_columns) > 0) {
  stop(
    paste(
      "Missing required columns:",
      paste(missing_columns, collapse = ", ")
    )
  )
}

# STEP 3: Dataset overview

cat("\n========== DATASET OVERVIEW ==========\n")

cat("Dataset:", basename(file_path), "\n")
cat("Total observations:", nrow(fish_data), "\n")
cat("Total variables:", ncol(fish_data), "\n")

numeric_vars <- names(fish_data)[
  sapply(fish_data, is.numeric)
]

categorical_vars <- names(fish_data)[
  sapply(fish_data, function(x) {
    is.character(x) || is.factor(x)
  })
]

cat("Numerical variables:", length(numeric_vars), "\n")
cat("Categorical/text variables:", length(categorical_vars), "\n")

cat("\nColumn names:\n")
print(names(fish_data))

cat("\nFirst six observations:\n")
print(head(fish_data))

cat("\nDataset structure:\n")
str(fish_data)

# STEP 4: Dataset quality verification

cat("\n========== DATA QUALITY ==========\n")

cat("Total missing values:", sum(is.na(fish_data)), "\n")
cat("Duplicated rows:", sum(duplicated(fish_data)), "\n")
cat("Duplicated fish IDs:", sum(duplicated(fish_data$fish_id)), "\n")
cat("Complete observations:", sum(complete.cases(fish_data)), "\n")
cat("Incomplete observations:", sum(!complete.cases(fish_data)), "\n")

cat("\nMissing values by column:\n")
print(colSums(is.na(fish_data)))

# STEP 5: Feed group verification

cat("\n========== FEED GROUPS ==========\n")

feed_frequency <- table(
  fish_data$feed_formula,
  useNA = "ifany"
)

print(feed_frequency)

cat(
  "Number of feed groups:",
  length(unique(na.omit(fish_data$feed_formula))),
  "\n"
)

# STEP 6: Descriptive statistics

cat("\n========== DESCRIPTIVE STATISTICS ==========\n")

print(summary(fish_data))

# STEP 7: Verify Omega-3 variable

if (!is.numeric(fish_data$omega3_mg_g)) {
  stop("Omega-3 concentration must be numerical.")
}

omega3 <- fish_data$omega3_mg_g
omega3 <- omega3[is.finite(omega3)]

if (length(omega3) < 2 || sd(omega3) == 0) {
  stop("Insufficient variation for the t-test.")
}

cat("\n========== OMEGA-3 SUMMARY ==========\n")

cat("Sample size:", length(omega3), "\n")
cat("Sample mean:", mean(omega3), "mg/g\n")
cat("Standard deviation:", sd(omega3), "\n")
cat("Excluded observations:",
    nrow(fish_data) - length(omega3), "\n")

# STEP 8: Define hypotheses

mu0 <- 12.0
alpha <- 0.05

cat("\n========== HYPOTHESIS TEST ==========\n")

cat("H0: Population mean = 12.0 mg/g\n")
cat("H1: Population mean != 12.0 mg/g\n")
cat("Significance level:", alpha, "\n")

# STEP 9: Perform One-Sample t-Test

t_test_result <- t.test(
  omega3,
  mu = mu0,
  alternative = "two.sided",
  conf.level = 0.95
)

print(t_test_result)

# STEP 10: Statistical decision

p_value <- t_test_result$p.value

decision <- if (p_value < alpha) {
  "Reject H0"
} else {
  "Fail to reject H0"
}

cat("\n========== STATISTICAL DECISION ==========\n")

cat("Decision:", decision, "\n")

if (p_value < alpha) {
  
  direction <- if (mean(omega3) > mu0) {
    "higher"
  } else {
    "lower"
  }
  
  cat(
    "There is sufficient statistical evidence that",
    "the population mean Omega-3 concentration",
    "differs from 12.0 mg/g.\n"
  )
  
  cat(
    "The observed sample mean is",
    direction,
    "than the reference value.\n"
  )
  
} else {
  
  cat(
    "There is insufficient statistical evidence",
    "that the population mean Omega-3 concentration",
    "differs from 12.0 mg/g.\n"
  )
  
}

# STEP 11: Prepare results table

results <- data.frame(
  Variable = "omega3_mg_g",
  Sample_Size = length(omega3),
  Sample_Mean = mean(omega3),
  Standard_Deviation = sd(omega3),
  Reference_Mean = mu0,
  T_Statistic = unname(t_test_result$statistic),
  Degrees_of_Freedom = unname(t_test_result$parameter),
  P_Value = p_value,
  CI_Lower = t_test_result$conf.int[1],
  CI_Upper = t_test_result$conf.int[2],
  Alpha = alpha,
  Decision = decision
)

cat("\n========== FINAL RESULTS TABLE ==========\n")

print(results, row.names = FALSE)

# STEP 12: Export verification results

output_dir <- "analysis_exports"

dir.create(
  output_dir,
  showWarnings = FALSE,
  recursive = TRUE
)

write.csv(
  results,
  file.path(output_dir, "One_Sample_TTest_Verification.csv"),
  row.names = FALSE
)

quality_summary <- data.frame(
  Observations = nrow(fish_data),
  Variables = ncol(fish_data),
  Numerical_Variables = length(numeric_vars),
  Categorical_Variables = length(categorical_vars),
  Missing_Values = sum(is.na(fish_data)),
  Duplicate_Rows = sum(duplicated(fish_data)),
  Duplicate_IDs = sum(duplicated(fish_data$fish_id)),
  Complete_Observations = sum(complete.cases(fish_data))
)

write.csv(
  quality_summary,
  file.path(output_dir, "Dataset_Verification.csv"),
  row.names = FALSE
)

write.csv(
  as.data.frame(feed_frequency),
  file.path(output_dir, "Feed_Group_Frequency.csv"),
  row.names = FALSE
)

# STEP 13: Completion message

cat("\n========================================\n")
cat("DATASET VERIFICATION COMPLETED\n")
cat("ONE-SAMPLE T-TEST COMPLETED\n")
cat("RESULTS EXPORTED SUCCESSFULLY\n")
cat("========================================\n")
