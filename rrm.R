# ============================================================================
# RELAPSED-RELATED MORTALITY (RRM) ANALYSIS PIPELINE
# Comparing Your Center with EBMT 2010-2016 Benchmark
# ============================================================================

# Load required libraries
library(tidyverse)
library(readxl)
library(survival)
library(cmprsk)
library(survminer)
library(lubridate)
library(gridExtra)
library(knitr)
library(kableExtra)
library(scales)

# Set theme for plots
theme_set(theme_minimal() + 
            theme(plot.title = element_text(size = 14, face = "bold"),
                  plot.subtitle = element_text(size = 12),
                  legend.position = "bottom"))

# ============================================================================
# SECTION 1: DATA LOADING AND PREPARATION
# ============================================================================

load_and_prepare_data <- function(file_path = "martabmt.xlsx") {
  # Load Excel data
  cat("Loading data from:", file_path, "\n")
  df <- read_excel(file_path, sheet = 1)
  
  # Convert date columns
  df <- df %>%
    mutate(
      data_trapianto = as.Date(data_triapaianto),
      ultimo_followup = as.Date(`Ultimo follow up`),
      data_nascita = as.Date(Data_nascita)
    )
  
  # Calculate follow-up time in months
  df <- df %>%
    mutate(
      followup_months = as.numeric(difftime(ultimo_followup, data_trapianto, units = "days")) / 30.44,
      followup_years = followup_months / 12
    )
  
  # Create status variables
  df <- df %>%
    mutate(
      rrm_status = as.numeric(rrm),
      nrm_status = as.numeric(nrm),
      death_status = as.numeric(Status),
      alive_status = 1 - death_status
    )
  
  # Filter valid cases (with follow-up data)
  df_valid <- df %>%
    filter(!is.na(followup_months) & followup_months >= 0)
  
  cat("Total patients loaded:", nrow(df), "\n")
  cat("Patients with valid follow-up:", nrow(df_valid), "\n\n")
  
  return(df_valid)
}

# ============================================================================
# SECTION 2: DESCRIPTIVE STATISTICS
# ============================================================================

calculate_descriptive_stats <- function(df) {
  stats <- list()
  
  # Basic counts
  stats$n_total <- nrow(df)
  stats$n_rrm <- sum(df$rrm_status == 1, na.rm = TRUE)
  stats$n_nrm <- sum(df$nrm_status == 1, na.rm = TRUE)
  stats$n_deaths <- sum(df$death_status == 1, na.rm = TRUE)
  stats$n_alive <- sum(df$alive_status == 1, na.rm = TRUE)
  
  # Rates
  stats$rrm_rate <- (stats$n_rrm / stats$n_total) * 100
  stats$nrm_rate <- (stats$n_nrm / stats$n_total) * 100
  stats$mortality_rate <- (stats$n_deaths / stats$n_total) * 100
  
  # Follow-up statistics
  stats$median_followup_months <- median(df$followup_months, na.rm = TRUE)
  stats$mean_followup_months <- mean(df$followup_months, na.rm = TRUE)
  stats$min_followup_months <- min(df$followup_months, na.rm = TRUE)
  stats$max_followup_months <- max(df$followup_months, na.rm = TRUE)
  
  # Age statistics
  stats$median_age <- median(df$age_al_tmo, na.rm = TRUE)
  stats$mean_age <- mean(df$age_al_tmo, na.rm = TRUE)
  
  return(stats)
}

print_descriptive_stats <- function(stats) {
  cat("=====================================\n")
  cat("DESCRIPTIVE STATISTICS\n")
  cat("=====================================\n\n")
  
  cat("Patient Cohort:\n")
  cat(sprintf("  Total patients: %d\n", stats$n_total))
  cat(sprintf("  Median age at transplant: %.1f years\n", stats$median_age))
  cat(sprintf("  Median follow-up: %.1f months (range: %.1f - %.1f)\n", 
              stats$median_followup_months, stats$min_followup_months, stats$max_followup_months))
  
  cat("\nOutcomes:\n")
  cat(sprintf("  Deaths: %d (%.1f%%)\n", stats$n_deaths, stats$mortality_rate))
  cat(sprintf("    - RRM: %d (%.1f%%)\n", stats$n_rrm, stats$rrm_rate))
  cat(sprintf("    - NRM: %d (%.1f%%)\n", stats$n_nrm, stats$nrm_rate))
  cat(sprintf("  Alive: %d (%.1f%%)\n", stats$n_alive, (stats$n_alive/stats$n_total)*100))
  cat("\n")
}

# ============================================================================
# SECTION 3: EBMT BENCHMARK DATA EXTRACTION
# ============================================================================

extract_ebmt_benchmark <- function() {
  # Extract EBMT 2010-2016 data from the green line in the PFS curve
  # These values are read from the graph
  ebmt_data <- tibble(
    months = c(0, 3, 6, 9, 12, 15, 18, 21, 24, 27, 30, 33, 36),
    pfs = c(100, 92, 88, 82, 78, 75, 73, 68, 64, 60, 56, 52, 48),
    # NRM estimates based on typical modern allo-BMT rates
    nrm_estimate = c(0, 3, 5, 7, 9, 10, 11, 12, 13, 13.5, 14, 14.5, 15)
  ) %>%
    mutate(
      total_failure = 100 - pfs,
      rrm_estimate = pmax(0, total_failure - nrm_estimate)
    )
  
  cat("=====================================\n")
  cat("EBMT 2010-2016 BENCHMARK DATA\n")
  cat("=====================================\n\n")
  
  print(ebmt_data %>% 
          select(months, pfs, total_failure, nrm_estimate, rrm_estimate) %>%
          kable(col.names = c("Months", "PFS (%)", "Failure (%)", "Est. NRM (%)", "Est. RRM (%)"),
                digits = 1, format = "simple"))
  
  cat("\n")
  
  return(ebmt_data)
}

# ============================================================================
# SECTION 4: CUMULATIVE INCIDENCE ANALYSIS
# ============================================================================

calculate_cumulative_incidence <- function(df) {
  # Prepare data for competing risks analysis
  df_ci <- df %>%
    mutate(
      event = case_when(
        rrm_status == 1 ~ 1,  # RRM event
        nrm_status == 1 ~ 2,  # NRM event
        TRUE ~ 0               # Censored
      ),
      time = followup_months
    )
  
  # Calculate cumulative incidence using competing risks
  ci_result <- cuminc(df_ci$time, df_ci$event, cencode = 0)
  
  # Extract timepoints for reporting
  timepoints <- c(3, 6, 9, 12, 18, 24, 30, 36)
  
  ci_summary <- tibble(months = timepoints) %>%
    mutate(
      rrm_ci = map_dbl(months, ~ {
        idx <- which.min(abs(ci_result$`1 1`$time - .x))
        if(length(idx) > 0 && ci_result$`1 1`$time[idx] <= .x + 3) {
          ci_result$`1 1`$est[idx] * 100
        } else {
          NA_real_
        }
      }),
      nrm_ci = map_dbl(months, ~ {
        idx <- which.min(abs(ci_result$`1 2`$time - .x))
        if(length(idx) > 0 && ci_result$`1 2`$time[idx] <= .x + 3) {
          ci_result$`1 2`$est[idx] * 100
        } else {
          NA_real_
        }
      })
    )
  
  return(list(ci_result = ci_result, ci_summary = ci_summary))
}

# ============================================================================
# SECTION 5: COMPARISON WITH EBMT
# ============================================================================

compare_with_ebmt <- function(df, stats, ebmt_data, ci_summary) {
  cat("=====================================\n")
  cat("COMPARISON WITH EBMT BENCHMARK\n")
  cat("=====================================\n\n")
  
  # Find closest EBMT timepoint to median follow-up
  closest_month <- ebmt_data$months[which.min(abs(ebmt_data$months - stats$median_followup_months))]
  ebmt_at_median <- ebmt_data %>% filter(months == closest_month)
  
  # Your center at median follow-up
  your_ci_at_median <- ci_summary %>% 
    filter(months == closest_month) %>%
    mutate(
      rrm_ci = if_else(is.na(rrm_ci), stats$rrm_rate, rrm_ci),
      nrm_ci = if_else(is.na(nrm_ci), stats$nrm_rate, nrm_ci)
    )
  
  comparison <- tibble(
    Metric = c("RRM", "NRM", "Total Mortality"),
    `Your Center` = c(
      sprintf("%.1f%%", your_ci_at_median$rrm_ci[1]),
      sprintf("%.1f%%", your_ci_at_median$nrm_ci[1]),
      sprintf("%.1f%%", your_ci_at_median$rrm_ci[1] + your_ci_at_median$nrm_ci[1])
    ),
    `EBMT Benchmark` = c(
      sprintf("%.1f%%", ebmt_at_median$rrm_estimate[1]),
      sprintf("%.1f%%", ebmt_at_median$nrm_estimate[1]),
      sprintf("%.1f%%", ebmt_at_median$total_failure[1])
    ),
    Difference = c(
      sprintf("%+.1f pp", your_ci_at_median$rrm_ci[1] - ebmt_at_median$rrm_estimate[1]),
      sprintf("%+.1f pp", your_ci_at_median$nrm_ci[1] - ebmt_at_median$nrm_estimate[1]),
      sprintf("%+.1f pp", (your_ci_at_median$rrm_ci[1] + your_ci_at_median$nrm_ci[1]) - ebmt_at_median$total_failure[1])
    )
  )
  
  cat(sprintf("At comparable follow-up (~%d months):\n\n", closest_month))
  print(kable(comparison, format = "simple"))
  
  # Interpretation
  cat("\n")
  if(your_ci_at_median$rrm_ci[1] < ebmt_at_median$rrm_estimate[1]) {
    cat("✓ Your center's RRM appears LOWER than EBMT benchmark\n")
  } else {
    cat("⚠ Your center's RRM appears HIGHER than EBMT benchmark\n")
  }
  
  cat("\nImportant considerations:\n")
  cat("- Your median follow-up is", sprintf("%.1f", stats$median_followup_months), "months\n")
  cat("- Small sample size (n =", stats$n_total, ") affects precision\n")
  cat("- Longer follow-up needed to capture late relapses\n\n")
  
  return(comparison)
}

# ============================================================================
# SECTION 6: VISUALIZATION
# ============================================================================

create_comparison_plots <- function(df, ebmt_data, ci_summary, stats) {
  
  # Plot 1: Cumulative Incidence Curves
  p1 <- ggplot() +
    # Your center's data
    geom_line(data = ci_summary %>% filter(!is.na(rrm_ci)), 
              aes(x = months, y = rrm_ci, color = "Your Center RRM"), 
              size = 1.2, linetype = "solid") +
    geom_point(data = ci_summary %>% filter(!is.na(rrm_ci)), 
               aes(x = months, y = rrm_ci, color = "Your Center RRM"), 
               size = 3) +
    
    geom_line(data = ci_summary %>% filter(!is.na(nrm_ci)), 
              aes(x = months, y = nrm_ci, color = "Your Center NRM"), 
              size = 1.2, linetype = "solid") +
    geom_point(data = ci_summary %>% filter(!is.na(nrm_ci)), 
               aes(x = months, y = nrm_ci, color = "Your Center NRM"), 
               size = 3) +
    
    # EBMT benchmark
    geom_line(data = ebmt_data, 
              aes(x = months, y = rrm_estimate, color = "EBMT 2010-2016 RRM"), 
              size = 1.2, linetype = "dashed") +
    geom_line(data = ebmt_data, 
              aes(x = months, y = nrm_estimate, color = "EBMT 2010-2016 NRM"), 
              size = 1.2, linetype = "dashed") +
    
    # Median follow-up line
    geom_vline(xintercept = stats$median_followup_months, 
               linetype = "dotted", alpha = 0.5) +
    annotate("text", x = stats$median_followup_months, y = 45, 
             label = sprintf("Median FU: %.1f mo", stats$median_followup_months),
             angle = 90, vjust = -0.5, size = 3) +
    
    scale_color_manual(values = c("Your Center RRM" = "#e74c3c",
                                  "Your Center NRM" = "#3498db",
                                  "EBMT 2010-2016 RRM" = "#27ae60",
                                  "EBMT 2010-2016 NRM" = "#9b59b6")) +
    scale_x_continuous(breaks = seq(0, 36, 6)) +
    scale_y_continuous(limits = c(0, 50), breaks = seq(0, 50, 10)) +
    labs(title = "Cumulative Incidence: Your Center vs EBMT Benchmark",
         subtitle = sprintf("Your center: n=%d patients, median follow-up %.1f months",
                            stats$n_total, stats$median_followup_months),
         x = "Months from Transplantation",
         y = "Cumulative Incidence (%)",
         color = NULL) +
    theme(legend.position = "bottom",
          legend.box = "vertical")
  
  # Plot 2: Bar chart comparison at median follow-up
  closest_month <- ebmt_data$months[which.min(abs(ebmt_data$months - stats$median_followup_months))]
  ebmt_at_median <- ebmt_data %>% filter(months == closest_month)
  
  comparison_data <- tibble(
    Source = rep(c("Your Center", "EBMT 2010-2016"), each = 2),
    Type = rep(c("RRM", "NRM"), 2),
    Value = c(stats$rrm_rate, stats$nrm_rate, 
              ebmt_at_median$rrm_estimate[1], ebmt_at_median$nrm_estimate[1])
  )
  
  p2 <- ggplot(comparison_data, aes(x = Source, y = Value, fill = Type)) +
    geom_bar(stat = "identity", position = "dodge", width = 0.7) +
    geom_text(aes(label = sprintf("%.1f%%", Value)), 
              position = position_dodge(width = 0.7), 
              vjust = -0.5, size = 4) +
    scale_fill_manual(values = c("RRM" = "#e74c3c", "NRM" = "#3498db")) +
    scale_y_continuous(limits = c(0, max(comparison_data$Value) * 1.2)) +
    labs(title = sprintf("Mortality Comparison at ~%d Months", closest_month),
         x = NULL,
         y = "Incidence (%)",
         fill = "Type") +
    theme(legend.position = "bottom")
  
  # Plot 3: Survival curves (if needed)
  km_overall <- survfit(Surv(followup_months, death_status) ~ 1, data = df)
  
  p3 <- ggsurvplot(
    km_overall,
    data = df,
    risk.table = TRUE,
    pval = FALSE,
    conf.int = TRUE,
    xlim = c(0, 36),
    break.time.by = 6,
    ggtheme = theme_minimal(),
    risk.table.y.text = FALSE,
    title = "Overall Survival - Your Center",
    xlab = "Months from Transplantation",
    ylab = "Overall Survival Probability"
  )
  
  # Combine plots
  final_plot <- grid.arrange(p1, p2, ncol = 1, heights = c(2, 1))
  
  return(list(p1 = p1, p2 = p2, p3 = p3, combined = final_plot))
}

# ============================================================================
# SECTION 7: STATISTICAL TESTS
# ============================================================================

perform_statistical_tests <- function(df, stats, ebmt_data) {
  cat("=====================================\n")
  cat("STATISTICAL ANALYSIS\n")
  cat("=====================================\n\n")
  
  # Gray's test for competing risks (if sample size permits)
  if(stats$n_total >= 20 && stats$n_rrm >= 2 && stats$n_nrm >= 2) {
    df_ci <- df %>%
      mutate(
        event = case_when(
          rrm_status == 1 ~ 1,
          nrm_status == 1 ~ 2,
          TRUE ~ 0
        ),
        time = followup_months
      )
    
    # Test between RRM and NRM
    gray_test <- cuminc(df_ci$time, df_ci$event, cencode = 0)
    cat("Gray's test for equality of CIF curves:\n")
    print(gray_test$Tests)
    cat("\n")
  } else {
    cat("Sample size too small for Gray's test\n\n")
  }
  
  # Confidence intervals for rates
  cat("95% Confidence Intervals (using exact binomial):\n")
  
  rrm_ci <- binom.test(stats$n_rrm, stats$n_total)$conf.int * 100
  nrm_ci <- binom.test(stats$n_nrm, stats$n_total)$conf.int * 100
  mort_ci <- binom.test(stats$n_deaths, stats$n_total)$conf.int * 100
  
  cat(sprintf("  RRM: %.1f%% (95%% CI: %.1f-%.1f%%)\n", 
              stats$rrm_rate, rrm_ci[1], rrm_ci[2]))
  cat(sprintf("  NRM: %.1f%% (95%% CI: %.1f-%.1f%%)\n", 
              stats$nrm_rate, nrm_ci[1], nrm_ci[2]))
  cat(sprintf("  Overall Mortality: %.1f%% (95%% CI: %.1f-%.1f%%)\n\n", 
              stats$mortality_rate, mort_ci[1], mort_ci[2]))
  
  return(list(rrm_ci = rrm_ci, nrm_ci = nrm_ci, mort_ci = mort_ci))
}

# ============================================================================
# SECTION 8: GENERATE REPORT
# ============================================================================

generate_report <- function(df, stats, ebmt_data, comparison, ci_summary, conf_intervals) {
  cat("\n")
  cat("=====================================\n")
  cat("FINAL REPORT SUMMARY\n")
  cat("=====================================\n\n")
  
  cat("KEY FINDINGS:\n")
  cat("--------------\n")
  
  # Main finding
  closest_month <- ebmt_data$months[which.min(abs(ebmt_data$months - stats$median_followup_months))]
  ebmt_at_median <- ebmt_data %>% filter(months == closest_month)
  
  if(stats$rrm_rate < ebmt_at_median$rrm_estimate[1]) {
    cat(sprintf("✓ Your center's RRM (%.1f%%) is LOWER than EBMT benchmark (%.1f%%)\n",
                stats$rrm_rate, ebmt_at_median$rrm_estimate[1]))
    cat(sprintf("  Absolute difference: %.1f percentage points\n\n",
                stats$rrm_rate - ebmt_at_median$rrm_estimate[1]))
  } else {
    cat(sprintf("⚠ Your center's RRM (%.1f%%) is HIGHER than EBMT benchmark (%.1f%%)\n",
                stats$rrm_rate, ebmt_at_median$rrm_estimate[1]))
    cat(sprintf("  Absolute difference: +%.1f percentage points\n\n",
                stats$rrm_rate - ebmt_at_median$rrm_estimate[1]))
  }
  
  cat("RECOMMENDATIONS:\n")
  cat("----------------\n")
  cat("1. Continue monitoring - median follow-up of", sprintf("%.1f", stats$median_followup_months), 
      "months may not capture late relapses\n")
  cat("2. Consider analyzing subgroups (disease type, conditioning intensity) when sample size permits\n")
  cat("3. Compare again at 12 and 24 months follow-up for more robust comparison\n")
  cat("4. Document and investigate any systematic differences in patient selection or treatment protocols\n\n")
  
  cat("LIMITATIONS:\n")
  cat("------------\n")
  cat("• Short follow-up (median", sprintf("%.1f", stats$median_followup_months), "months)\n")
  cat("• Small sample size (n =", stats$n_total, ")\n")
  cat("• EBMT data represents multicenter experience with longer follow-up\n")
  cat("• NRM in EBMT data is estimated based on typical rates\n")
  cat("• Patient selection and treatment protocols may differ\n\n")
  
  # Save summary to CSV
  summary_table <- tibble(
    Metric = c("Total Patients", "Median Follow-up (months)", "RRM Cases", "RRM Rate (%)", 
               "NRM Cases", "NRM Rate (%)", "Total Deaths", "Mortality Rate (%)",
               "EBMT RRM at comparable timepoint (%)", "EBMT NRM at comparable timepoint (%)",
               "Difference in RRM (percentage points)"),
    Value = c(stats$n_total, round(stats$median_followup_months, 1), stats$n_rrm, round(stats$rrm_rate, 1),
              stats$n_nrm, round(stats$nrm_rate, 1), stats$n_deaths, round(stats$mortality_rate, 1),
              round(ebmt_at_median$rrm_estimate[1], 1), round(ebmt_at_median$nrm_estimate[1], 1),
              round(stats$rrm_rate - ebmt_at_median$rrm_estimate[1], 1))
  )
  
  write_csv(summary_table, "rrm_analysis_summary.csv")
  cat("Summary statistics saved to: rrm_analysis_summary.csv\n")
  
  return(summary_table)
}

# ============================================================================
# MAIN ANALYSIS PIPELINE
# ============================================================================

run_complete_analysis <- function(file_path = "martabmt.xlsx") {
  
  cat("\n")
  cat("╔══════════════════════════════════════════════════════════════╗\n")
  cat("║     RELAPSED-RELATED MORTALITY ANALYSIS PIPELINE            ║\n")
  cat("║     Comparing Your Center with EBMT 2010-2016 Benchmark     ║\n")
  cat("╚══════════════════════════════════════════════════════════════╝\n")
  cat("\n")
  
  # Step 1: Load and prepare data
  cat("Step 1: Loading and preparing data...\n")
  df <- load_and_prepare_data(file_path)
  
  # Step 2: Calculate descriptive statistics
  cat("Step 2: Calculating descriptive statistics...\n")
  stats <- calculate_descriptive_stats(df)
  print_descriptive_stats(stats)
  
  # Step 3: Extract EBMT benchmark
  cat("Step 3: Extracting EBMT benchmark data...\n")
  ebmt_data <- extract_ebmt_benchmark()
  
  # Step 4: Calculate cumulative incidence
  cat("Step 4: Performing competing risks analysis...\n")
  ci_analysis <- calculate_cumulative_incidence(df)
  ci_summary <- ci_analysis$ci_summary
  
  # Step 5: Compare with EBMT
  cat("Step 5: Comparing with EBMT benchmark...\n")
  comparison <- compare_with_ebmt(df, stats, ebmt_data, ci_summary)
  
  # Step 6: Statistical tests
  cat("Step 6: Performing statistical tests...\n")
  conf_intervals <- perform_statistical_tests(df, stats, ebmt_data)
  
  # Step 7: Create visualizations
  cat("Step 7: Creating visualizations...\n")
  plots <- create_comparison_plots(df, ebmt_data, ci_summary, stats)
  
  # Save main comparison plot
  ggsave("rrm_comparison_plot.png", plot = plots$p1, width = 10, height = 8, dpi = 300)
  ggsave("rrm_bar_comparison.png", plot = plots$p2, width = 8, height = 6, dpi = 300)
  cat("Plots saved: rrm_comparison_plot.png, rrm_bar_comparison.png\n")
  
  # Step 8: Generate final report
  cat("Step 8: Generating final report...\n")
  report_summary <- generate_report(df, stats, ebmt_data, comparison, ci_summary, conf_intervals)
  
  cat("\n")
  cat("╔══════════════════════════════════════════════════════════════╗\n")
  cat("║                    ANALYSIS COMPLETE                        ║\n")
  cat("╚══════════════════════════════════════════════════════════════╝\n")
  cat("\n")
  
  # Return all results
  return(list(
    data = df,
    stats = stats,
    ebmt_data = ebmt_data,
    ci_analysis = ci_analysis,
    comparison = comparison,
    conf_intervals = conf_intervals,
    plots = plots,
    report_summary = report_summary
  ))
}

# ============================================================================
# RUN THE ANALYSIS
# ============================================================================

# Execute the complete pipeline
results <- run_complete_analysis("martabmt.xlsx")

# Access specific results if needed:
# results$stats        # Descriptive statistics
# results$comparison   # Comparison table
# results$plots$p1     # Main comparison plot
# results$plots$p2     # Bar chart comparison
# results$ebmt_data    # EBMT benchmark data

# Additional analysis can be performed using the results object
# For example, to see the cumulative incidence at specific timepoints:
print(results$ci_analysis$ci_summary)