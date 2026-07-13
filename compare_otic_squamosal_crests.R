# Compare combined versus separate otic and squamosal crest counts
# Eurycea bislineata cranial skeletal manuscript
# Prepared for Dustin Siegel and Tyler Steven Coleman

##### PACKAGES ####
# This script uses only base R, so no additional packages are required.

##### FILES ####
# Keep this script in the same folder as the two CSV files below.
original_file <- "dustin_2025_data(1).csv"
crest_file    <- "otic_squamosal_individual_data.csv"

##### IMPORT AND FORMAT DATA ####
original <- read.csv(original_file, check.names = FALSE)
crests   <- read.csv(crest_file, check.names = FALSE)

original$ID <- as.character(original$ID)
crests$ID   <- as.character(crests$ID)

# Coerce measurement columns to numeric. The original CSV contains some
# text-form missing values (for example, "nan") that should become NA.
numeric_columns <- c(
  "SVL", "otic_crest_number", "maxillary_teeth_number",
  "dentary_teeth_number", "maxillary_teeth_size", "dentary_teeth_size"
)
original[numeric_columns] <- lapply(
  original[numeric_columns],
  function(x) suppressWarnings(as.numeric(x))
)

# Standardize the non-mating label used across the two source files.
original$mating_condition <- gsub("_", "-", original$mating_condition)
crests$mating_condition <- gsub("_", "-", crests$mating_condition)

original$mating_condition <- factor(
  original$mating_condition,
  levels = c("mating", "non-mating")
)
crests$mating_condition <- factor(
  crests$mating_condition,
  levels = c("mating", "non-mating")
)

# Reduce the original tooth-level dataset to one row per individual.
# Tooth sizes are averaged within individuals for the correlation analyses.
individual_original <- aggregate(
  cbind(SVL,
        otic_crest_number,
        maxillary_teeth_number,
        dentary_teeth_number,
        maxillary_teeth_size,
        dentary_teeth_size) ~ ID + mating_condition,
  data = original,
  FUN = function(x) mean(x, na.rm = TRUE)
)

# Rename the original variable to make clear that it was the combined count.
names(individual_original)[names(individual_original) == "otic_crest_number"] <-
  "original_combined_crest_number"

# Join the newly separated crest counts to the original individual-level data.
dat <- merge(
  individual_original,
  crests,
  by = c("ID", "SVL", "mating_condition"),
  all = TRUE,
  sort = FALSE
)

# Check that all individuals matched correctly.
if (anyNA(dat$original_combined_crest_number) ||
    anyNA(dat$otic_crest_number) ||
    anyNA(dat$squamosal_crest_number)) {
  warning("At least one individual did not match between datasets. Inspect 'crest_data_merge_check.csv'.")
}
write.csv(dat, "crest_data_merge_check.csv", row.names = FALSE)

##### VERIFY THE ORIGINAL COMBINED COUNTS ####
dat$recalculated_combined_crest_number <-
  dat$otic_crest_number + dat$squamosal_crest_number

dat$combined_counts_match <- with(
  dat,
  original_combined_crest_number == recalculated_combined_crest_number
)

cat("\nVERIFYING ORIGINAL COMBINED COUNTS\n")
cat("---------------------------------\n")
print(table(dat$combined_counts_match, useNA = "ifany"))

if (all(dat$combined_counts_match, na.rm = TRUE)) {
  cat("All original combined counts equal otic + squamosal counts.\n")
} else {
  cat("WARNING: Some original combined counts do not equal otic + squamosal counts.\n")
}

##### DESCRIPTIVE STATISTICS ####
cv <- function(x) {
  100 * sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE)
}

describe_trait <- function(x, trait_name) {
  data.frame(
    trait = trait_name,
    n = sum(!is.na(x)),
    mean = mean(x, na.rm = TRUE),
    sd = sd(x, na.rm = TRUE),
    minimum = min(x, na.rm = TRUE),
    maximum = max(x, na.rm = TRUE),
    cv_percent = cv(x),
    stringsAsFactors = FALSE
  )
}

descriptive_results <- rbind(
  describe_trait(dat$original_combined_crest_number, "original combined"),
  describe_trait(dat$recalculated_combined_crest_number, "recalculated combined"),
  describe_trait(dat$otic_crest_number, "otic"),
  describe_trait(dat$squamosal_crest_number, "squamosal")
)

cat("\nDESCRIPTIVE STATISTICS\n")
cat("----------------------\n")
print(descriptive_results, row.names = FALSE)
write.csv(descriptive_results, "crest_descriptive_statistics.csv", row.names = FALSE)

##### MODEL-COMPARISON FUNCTIONS ####
extract_lm <- function(model, trait, predictor) {
  coef_table <- summary(model)$coefficients
  term <- rownames(coef_table)[2]
  ci <- confint(model)[2, ]
  data.frame(
    trait = trait,
    predictor = predictor,
    term = term,
    estimate = unname(coef(model)[2]),
    lower_95_CI = unname(ci[1]),
    upper_95_CI = unname(ci[2]),
    statistic = unname(coef_table[2, "t value"]),
    p_value = unname(coef_table[2, "Pr(>|t|)"]),
    r_squared = summary(model)$r.squared,
    stringsAsFactors = FALSE
  )
}

traits <- c(
  original_combined = "original_combined_crest_number",
  recalculated_combined = "recalculated_combined_crest_number",
  otic = "otic_crest_number",
  squamosal = "squamosal_crest_number"
)

mating_models <- lapply(traits, function(response) {
  lm(reformulate("mating_condition", response = response), data = dat)
})

svl_models <- lapply(traits, function(response) {
  lm(reformulate("SVL", response = response), data = dat)
})

mating_results <- do.call(
  rbind,
  Map(extract_lm, mating_models, names(mating_models), MoreArgs = list(predictor = "mating condition"))
)
svl_results <- do.call(
  rbind,
  Map(extract_lm, svl_models, names(svl_models), MoreArgs = list(predictor = "SVL"))
)

model_results <- rbind(mating_results, svl_results)
rownames(model_results) <- NULL

cat("\nLINEAR-MODEL RESULTS\n")
cat("--------------------\n")
print(model_results, row.names = FALSE)
write.csv(model_results, "crest_model_comparison.csv", row.names = FALSE)

##### OPTIONAL SENSITIVITY ANALYSIS FOR SQUAMOSAL CRESTS ####
# Squamosal counts are only 0 or 2 in these data. This makes presence/absence
# biologically equivalent to the count, so logistic regression is a useful
# sensitivity check in addition to reproducing the manuscript's linear models.
dat$squamosal_present <- as.integer(dat$squamosal_crest_number > 0)

squamosal_logit_mating <- glm(
  squamosal_present ~ mating_condition,
  family = binomial,
  data = dat
)
squamosal_logit_svl <- glm(
  squamosal_present ~ SVL,
  family = binomial,
  data = dat
)

extract_glm <- function(model, predictor) {
  coef_table <- summary(model)$coefficients
  data.frame(
    predictor = predictor,
    term = rownames(coef_table)[2],
    log_odds_estimate = coef_table[2, "Estimate"],
    odds_ratio = exp(coef_table[2, "Estimate"]),
    statistic = coef_table[2, "z value"],
    p_value = coef_table[2, "Pr(>|z|)"],
    stringsAsFactors = FALSE
  )
}

squamosal_logistic_results <- rbind(
  extract_glm(squamosal_logit_mating, "mating condition"),
  extract_glm(squamosal_logit_svl, "SVL")
)
write.csv(
  squamosal_logistic_results,
  "squamosal_logistic_sensitivity.csv",
  row.names = FALSE
)

##### CORRELATION COMPARISON ####
# Reproduce the manuscript correlation matrix three ways: using the combined,
# otic-only, and squamosal-only crest variables.
other_traits <- c(
  "maxillary_teeth_number",
  "dentary_teeth_number",
  "maxillary_teeth_size",
  "dentary_teeth_size"
)

correlation_table <- function(crest_variable, crest_label) {
  out <- lapply(other_traits, function(other_variable) {
    test <- cor.test(
      dat[[crest_variable]],
      dat[[other_variable]],
      method = "pearson",
      use = "complete.obs"
    )
    data.frame(
      crest_trait = crest_label,
      other_trait = other_variable,
      r = unname(test$estimate),
      lower_95_CI = unname(test$conf.int[1]),
      upper_95_CI = unname(test$conf.int[2]),
      p_value = test$p.value,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, out)
}

correlation_results <- rbind(
  correlation_table("original_combined_crest_number", "original combined"),
  correlation_table("otic_crest_number", "otic"),
  correlation_table("squamosal_crest_number", "squamosal")
)
rownames(correlation_results) <- NULL

cat("\nCORRELATION RESULTS\n")
cat("-------------------\n")
print(correlation_results, row.names = FALSE)
write.csv(correlation_results, "crest_correlation_comparison.csv", row.names = FALSE)

##### SIMPLE PLOTS FOR VISUAL COMPARISON ####
pdf("crest_comparison_diagnostic_plots.pdf", width = 8, height = 8)
par(mfrow = c(2, 2))

boxplot(original_combined_crest_number ~ mating_condition,
        data = dat,
        xlab = "Mating condition",
        ylab = "Combined crest number",
        main = "Original combined counts")

boxplot(otic_crest_number ~ mating_condition,
        data = dat,
        xlab = "Mating condition",
        ylab = "Otic crest number",
        main = "Otic crests")

boxplot(squamosal_crest_number ~ mating_condition,
        data = dat,
        xlab = "Mating condition",
        ylab = "Squamosal crest number",
        main = "Squamosal crests")

plot(jitter(dat$otic_crest_number, amount = 0.08),
     jitter(dat$squamosal_crest_number, amount = 0.08),
     xlab = "Otic crest number",
     ylab = "Squamosal crest number",
     main = "Separated crest counts")

dev.off()

##### AUTOMATED INTERPRETIVE SUMMARY ####
get_p <- function(results, trait, predictor) {
  results$p_value[results$trait == trait & results$predictor == predictor]
}

combined_mating_p <- get_p(model_results, "original_combined", "mating condition")
otic_mating_p     <- get_p(model_results, "otic", "mating condition")
squamosal_mating_p <- get_p(model_results, "squamosal", "mating condition")
combined_svl_p    <- get_p(model_results, "original_combined", "SVL")
otic_svl_p        <- get_p(model_results, "otic", "SVL")
squamosal_svl_p   <- get_p(model_results, "squamosal", "SVL")

same_mating_conclusion <- (combined_mating_p < 0.05) == (otic_mating_p < 0.05)
same_svl_conclusion    <- (combined_svl_p < 0.05) == (otic_svl_p < 0.05)

summary_lines <- c(
  paste0("All combined counts matched: ", all(dat$combined_counts_match, na.rm = TRUE)),
  paste0("Combined mating-condition p-value: ", signif(combined_mating_p, 4)),
  paste0("Otic-only mating-condition p-value: ", signif(otic_mating_p, 4)),
  paste0("Squamosal-only mating-condition p-value: ", signif(squamosal_mating_p, 4)),
  paste0("Combined SVL p-value: ", signif(combined_svl_p, 4)),
  paste0("Otic-only SVL p-value: ", signif(otic_svl_p, 4)),
  paste0("Squamosal-only SVL p-value: ", signif(squamosal_svl_p, 4)),
  paste0("Combined and otic-only mating conclusions agree: ", same_mating_conclusion),
  paste0("Combined and otic-only SVL conclusions agree: ", same_svl_conclusion)
)

writeLines(summary_lines, "crest_analysis_summary.txt")
cat("\nINTERPRETIVE SUMMARY\n")
cat("--------------------\n")
cat(paste(summary_lines, collapse = "\n"), "\n")

cat("\nAnalysis complete. CSV result tables, a diagnostic PDF, and a text summary were written to the working directory.\n")
