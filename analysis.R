# Fix Reversed Status Coding in BMT Dataset

library(survival)
library(survminer)
library(tidyverse)

# Read your cleaned data
data <- readRDS("bmt_data_cleaned.rds")

# Check current Status distribution
cat("=== CURRENT STATUS CODING ===\n")
cat("Status value counts:\n")
print(table(data$Status, useNA = "always"))

# Calculate what the survival rate should be
total_patients <- sum(!is.na(data$Status))
current_status_1 <- sum(data$Status == 1, na.rm = TRUE)
current_status_0 <- sum(data$Status == 0, na.rm = TRUE)

cat("\nWith current coding:\n")
cat(sprintf("  If Status=1 means death: %.1f%% mortality\n", 100 * current_status_1 / total_patients))
cat(sprintf("  If Status=0 means death: %.1f%% mortality\n", 100 * current_status_0 / total_patients))

# REVERSE THE STATUS CODING
cat("\n=== REVERSING STATUS CODING ===\n")
data$Status_corrected <- 1 - data$Status

# Verify the correction
cat("After reversal:\n")
print(table(Original = data$Status, Corrected = data$Status_corrected, useNA = "always"))

deaths_corrected <- sum(data$Status_corrected == 1, na.rm = TRUE)
alive_corrected <- sum(data$Status_corrected == 0, na.rm = TRUE)

cat(sprintf("\nCorrected coding:\n"))
cat(sprintf("  Deaths (Status_corrected=1): %d (%.1f%%)\n", 
            deaths_corrected, 100 * deaths_corrected / total_patients))
cat(sprintf("  Alive/Censored (Status_corrected=0): %d (%.1f%%)\n", 
            alive_corrected, 100 * alive_corrected / total_patients))

# Filter for valid survival data
data_surv <- data %>%
  filter(!is.na(Status_corrected) & 
           !is.na(survival_days) & 
           survival_days >= 0)

cat(sprintf("\nPatients with valid survival data: %d\n", nrow(data_surv)))

# Create survival object with CORRECTED status
surv_obj <- Surv(time = data_surv$survival_days, 
                 event = data_surv$Status_corrected)

# Fit Kaplan-Meier with corrected data
km_fit <- survfit(surv_obj ~ 1)

# Print summary
cat("\n=== CORRECTED SURVIVAL ANALYSIS ===\n")
print(km_fit)

# Calculate median survival
median_surv <- surv_median(km_fit)
cat(sprintf("\nMedian survival: %s\n", 
            ifelse(is.na(median_surv$median), 
                   "Not reached (good!)", 
                   paste(round(median_surv$median, 1), "days"))))

# Create CORRECTED Kaplan-Meier plot
km_plot <- ggsurvplot(
  km_fit,
  data = data_surv,
  conf.int = TRUE,
  pval = FALSE,
  risk.table = TRUE,
  risk.table.height = 0.25,
  surv.median.line = "hv",
  ggtheme = theme_bw(),
  palette = "#2E9FDF",
  title = "Kaplan-Meier Survival Curve - BMT Cohort (Corrected)",
  subtitle = sprintf("N = %d | Deaths = %d (%.1f%%)", 
                     nrow(data_surv), 
                     deaths_corrected,
                     100 * deaths_corrected / nrow(data_surv)),
  xlab = "Time from Transplant (days)",
  ylab = "Overall Survival Probability",
  break.time.by = 100,
  risk.table.y.text.col = TRUE,
  risk.table.fontsize = 4
)

print(km_plot)

# Survival at key timepoints
cat("\n=== SURVIVAL PROBABILITIES ===\n")
times <- c(30, 60, 90, 180, 365)
surv_summary <- summary(km_fit, times = times)

for (i in seq_along(surv_summary$time)) {
  cat(sprintf("Day %3d: %.1f%% (95%% CI: %.1f-%.1f%%)\n",
              surv_summary$time[i],
              surv_summary$surv[i] * 100,
              surv_summary$lower[i] * 100,
              surv_summary$upper[i] * 100))
}

# Compare original vs corrected visually
par(mfrow = c(1, 2))

# Wrong plot (original)
km_wrong <- survfit(Surv(survival_days, Status) ~ 1, data = data_surv)
plot(km_wrong, main = "WRONG (Original Status)", 
     xlab = "Days", ylab = "Survival", col = "red")
text(200, 0.5, sprintf("Appears to show\n%.0f%% mortality", 
                       100 * (1 - min(km_wrong$surv))), col = "red")

# Correct plot
km_correct <- survfit(Surv(survival_days, Status_corrected) ~ 1, data = data_surv)
plot(km_correct, main = "CORRECT (Reversed Status)", 
     xlab = "Days", ylab = "Survival", col = "blue")
text(200, 0.5, sprintf("Shows actual\n%.0f%% mortality", 
                       100 * (1 - min(km_correct$surv))), col = "blue")

# Save corrected plot
ggsave("km_survival_CORRECTED.png", plot = km_plot$plot, 
       width = 10, height = 8, dpi = 300)
cat("\n=== SAVED CORRECTED PLOT as 'km_survival_CORRECTED.png' ===\n")

# Save corrected data
data$Status_original <- data$Status
data$Status <- data$Status_corrected
data$Status_corrected <- NULL  # Remove temporary column

saveRDS(data, "bmt_data_CORRECTED.rds")
cat("\nSaved corrected data as 'bmt_data_CORRECTED.rds'\n")
cat("The Status column now uses standard coding (1=death, 0=alive)\n")