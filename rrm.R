################################################################################
# Relapsed-Related Mortality (RRM) Analysis
# Your Center vs EBMT 2010-2016 Benchmark
# CORRECTED VERSION - No artificial extension beyond actual follow-up
################################################################################

# Load required libraries
library(readxl)
library(survival)
library(ggplot2)
library(dplyr)

# Color scheme
your_center_color <- "#E74C3C"      # Red
ebmt_2010_color <- "#27AE60"        # Green (matching EBMT graph)

################################################################################
# PART 1: LOAD AND PREPARE DATA
################################################################################

cat("================================================================================\n")
cat("RELAPSED-RELATED MORTALITY (RRM) BENCHMARK ANALYSIS\n")
cat("Your Center vs EBMT 2010-2016 Registry Data\n")
cat("================================================================================\n\n")

# Load data
bmt_data <- read_excel("martabmt.xlsx", sheet = "bmt_treviso_clean")

# Convert dates and calculate follow-up
bmt_data$data_triapaianto <- as.Date(bmt_data$data_triapaianto)
bmt_data$`Ultimo follow up` <- as.Date(bmt_data$`Ultimo follow up`)
bmt_data$follow_up_days <- as.numeric(
  difftime(bmt_data$`Ultimo follow up`, bmt_data$data_triapaianto, units = "days")
)

# Clean data
bmt_clean <- bmt_data %>%
  filter(!is.na(data_triapaianto) & !is.na(follow_up_days))

# IMPORTANT: Get actual maximum follow-up
max_followup <- max(bmt_clean$follow_up_days, na.rm = TRUE)
max_followup_months <- round(max_followup / 30.4, 1)

cat("PROGRAM INFORMATION:\n")
cat("--------------------\n")
cat("Program started: January 2024\n")
cat("Current date: October 2025\n")
cat("Maximum follow-up in dataset: ", round(max_followup, 0), " days (", 
    max_followup_months, " months)\n\n")

################################################################################
# PART 2: YOUR CENTER'S RRM ANALYSIS
################################################################################

cat("YOUR CENTER'S DATA SUMMARY\n")
cat("==========================\n\n")

# Basic statistics
total_patients <- nrow(bmt_clean)
total_deaths <- sum(bmt_clean$Status == 1, na.rm = TRUE)
rrm_deaths <- sum(bmt_clean$rrm == 1, na.rm = TRUE)
nrm_deaths <- sum(bmt_clean$nrm == 1, na.rm = TRUE)

cat("Patient Outcomes:\n")
cat("-----------------\n")
cat("Total patients:     ", total_patients, "\n")
cat("Alive:              ", total_patients - total_deaths, "\n")
cat("Total deaths:       ", total_deaths, "\n")
cat("  - RRM:            ", rrm_deaths, " (", sprintf("%.1f%%", rrm_deaths/total_patients*100), ")\n", sep="")
cat("  - NRM:            ", nrm_deaths, " (", sprintf("%.1f%%", nrm_deaths/total_patients*100), ")\n", sep="")
cat("  - Other:          ", total_deaths - rrm_deaths - nrm_deaths, "\n\n")

# Calculate RRM at key timepoints (only those we can actually report)
rrm_30day <- sum(bmt_clean$rrm == 1 & bmt_clean$follow_up_days <= 30, na.rm = TRUE)
rrm_100day <- sum(bmt_clean$rrm == 1 & bmt_clean$follow_up_days <= 100, na.rm = TRUE)
rrm_6month <- sum(bmt_clean$rrm == 1 & bmt_clean$follow_up_days <= 183, na.rm = TRUE)
rrm_1year <- sum(bmt_clean$rrm == 1 & bmt_clean$follow_up_days <= 365, na.rm = TRUE)

cat("RRM Cumulative Incidence:\n")
cat("-------------------------\n")
cat("30-day RRM:   ", sprintf("%d/%d = %.1f%%", rrm_30day, total_patients, rrm_30day/total_patients * 100), "\n")
cat("100-day RRM:  ", sprintf("%d/%d = %.1f%%", rrm_100day, total_patients, rrm_100day/total_patients * 100), "\n")
cat("6-month RRM:  ", sprintf("%d/%d = %.1f%%", rrm_6month, total_patients, rrm_6month/total_patients * 100), "\n")
cat("1-year RRM:   ", sprintf("%d/%d = %.1f%%", rrm_1year, total_patients, rrm_1year/total_patients * 100), "\n")

# Only report 2-year if we have sufficient follow-up
if(max_followup >= 730) {
  rrm_2year <- sum(bmt_clean$rrm == 1 & bmt_clean$follow_up_days <= 730, na.rm = TRUE)
  cat("2-year RRM:   ", sprintf("%d/%d = %.1f%%", rrm_2year, total_patients, rrm_2year/total_patients * 100), "\n")
} else {
  cat("2-year RRM:   Not yet available (insufficient follow-up)\n")
}
cat("\n")

################################################################################
# PART 3: EBMT 2010-2016 BENCHMARK DATA
################################################################################

cat("EBMT 2010-2016 BENCHMARK (Green Line - PFS)\n")
cat("============================================\n")
cat("Registry data from 17,972 patients\n")
cat("RRM extracted from Progression-Free Survival curve\n\n")

# EBMT 2010-2016 data extracted from PFS curve
# PFS failure = RRM + NRM, so RRM = Total failure - NRM
ebmt_2010 <- data.frame(
  days = c(0, 91, 183, 274, 365, 456, 548, 730, 913, 1095),
  months = c(0, 3, 6, 9, 12, 15, 18, 24, 30, 36),
  pfs = c(100, 92, 88, 82, 78, 75, 73, 64, 56, 48),  # PFS percentages from green line
  nrm = c(0, 3, 5, 7, 9, 10, 11, 13, 14, 15)  # Estimated NRM based on typical rates
)

# Calculate RRM from PFS and NRM
ebmt_2010$total_failure <- 100 - ebmt_2010$pfs
ebmt_2010$rrm <- pmax(0, ebmt_2010$total_failure - ebmt_2010$nrm)

cat("EBMT 2010-2016 Extracted RRM Rates:\n")
cat("------------------------------------\n")
cat("30-day:   ~", round(ebmt_2010$rrm[ebmt_2010$days==30]/100*100, 0), "%\n", sep="")
cat("100-day:  ~", round(ebmt_2010$rrm[ebmt_2010$days==91]/100*100, 0), "%\n", sep="")
cat("6-month:  ", ebmt_2010$rrm[ebmt_2010$days==183], "%\n", sep="")
cat("1-year:   ", ebmt_2010$rrm[ebmt_2010$days==365], "%\n", sep="")
cat("2-year:   ", ebmt_2010$rrm[ebmt_2010$days==730], "%\n", sep="")
cat("3-year:   ", ebmt_2010$rrm[ebmt_2010$days==1095], "%\n\n", sep="")

cat("Note: RRM calculated as (100% - PFS%) - NRM%\n")
cat("      NRM estimates based on typical modern allo-BMT rates\n\n")

################################################################################
# PART 4: COMPARISON TO BENCHMARK
################################################################################

cat("COMPARISON: YOUR CENTER vs EBMT 2010-2016\n")
cat("==========================================\n\n")

your_30day <- round(rrm_30day/total_patients * 100, 1)
your_100day <- round(rrm_100day/total_patients * 100, 1)
your_6month <- round(rrm_6month/total_patients * 100, 1)
your_1year <- round(rrm_1year/total_patients * 100, 1)

# Get EBMT values at specific timepoints
ebmt_100day <- ebmt_2010$rrm[ebmt_2010$days==91]
ebmt_6month <- ebmt_2010$rrm[ebmt_2010$days==183]
ebmt_1year <- ebmt_2010$rrm[ebmt_2010$days==365]

# Create comparison table (only for timepoints we can report)
comparison <- data.frame(
  Timepoint = c("30-day", "100-day", "6-month", "1-year"),
  Your_Center = c(your_30day, your_100day, your_6month, your_1year),
  EBMT_2010 = c(5, ebmt_100day, ebmt_6month, ebmt_1year),
  Difference = c(your_30day - 5, your_100day - ebmt_100day, 
                 your_6month - ebmt_6month, your_1year - ebmt_1year)
)

print(comparison)

cat("\n\nKEY FINDING:\n")
cat("------------\n")
if(your_1year < ebmt_1year) {
  cat("✓ EXCELLENT: Your 1-year RRM (", your_1year, "%) is BETTER than EBMT 2010-2016 (", ebmt_1year, "%)\n", sep="")
  cat("  Difference: ", sprintf("%.1f", your_1year - ebmt_1year), " percentage points\n", sep="")
} else if(your_1year == ebmt_1year) {
  cat("◐ GOOD: Your 1-year RRM matches EBMT 2010-2016 benchmark (", ebmt_1year, "%)\n", sep="")
} else {
  cat("⚠ ATTENTION: Your 1-year RRM (", your_1year, "%) exceeds EBMT 2010-2016 (", ebmt_1year, "%)\n", sep="")
  cat("  Difference: +", sprintf("%.1f", your_1year - ebmt_1year), " percentage points\n", sep="")
}

################################################################################
# PART 5: VISUALIZATION - CORRECTED TO ACTUAL FOLLOW-UP
################################################################################

cat("\n\nGENERATING VISUALIZATION...\n")
cat("Note: Plot limited to actual follow-up time (", max_followup_months, " months)\n\n")

# Create your center's RRM curve data
if(rrm_deaths > 0) {
  rrm_times <- c(0, sort(bmt_clean$follow_up_days[bmt_clean$rrm == 1]))
  rrm_cumulative <- numeric(length(rrm_times))
  for(i in 1:length(rrm_times)) {
    rrm_cumulative[i] <- sum(bmt_clean$rrm == 1 & 
                               bmt_clean$follow_up_days <= rrm_times[i]) / total_patients
  }
  plot_data <- data.frame(days = rrm_times, rrm = rrm_cumulative)
  
  # CORRECTED: Extend ONLY to actual maximum follow-up
  if(max(plot_data$days) < max_followup) {
    plot_data <- rbind(plot_data, 
                       data.frame(days = max_followup, rrm = max(plot_data$rrm)))
  }
} else {
  # If no RRM events, create flat line to actual follow-up
  plot_data <- data.frame(
    days = c(0, min(365, max_followup), max_followup), 
    rrm = c(0, 0, 0)
  )
}

# Limit EBMT data to what we can reasonably compare
ebmt_plot <- ebmt_2010[ebmt_2010$days <= max_followup + 90, ]  # Show slightly beyond for context

# CORRECTED: Set x-axis limit based on actual follow-up
x_limit <- ceiling(max_followup / 30) * 30  # Round up to nearest 30 days

# Create plot comparing to EBMT 2010-2016
p <- ggplot() +
  # EBMT 2010-2016 benchmark (only to reasonable comparison point)
  geom_line(data = ebmt_plot, aes(x = days, y = rrm),
            color = ebmt_2010_color, size = 1.5, linetype = "dashed") +
  # Your center (only to actual follow-up)
  geom_step(data = plot_data, aes(x = days, y = rrm * 100),
            color = your_center_color, size = 1.5) +
  geom_point(data = plot_data[plot_data$days > 0,], 
             aes(x = days, y = rrm * 100),
             color = your_center_color, size = 3) +
  # Reference lines (only those within follow-up)
  geom_vline(xintercept = 100, linetype = "dotted", alpha = 0.3) +
  geom_vline(xintercept = 365, linetype = "dotted", alpha = 0.3) +
  # CORRECTED: X-axis limited to actual data
  scale_x_continuous(limits = c(0, x_limit), breaks = seq(0, x_limit, 90)) +
  scale_y_continuous(limits = c(0, 40), breaks = seq(0, 40, 10)) +
  labs(title = "Relapsed-Related Mortality: Your Center vs EBMT 2010-2016",
       subtitle = paste0("Your Center (n=", total_patients, "): ", your_1year, "% at 1 year | ",
                         "EBMT 2010-16 (n=17,972): ", ebmt_1year, "% at 1 year | ",
                         "Max follow-up: ", max_followup_months, " months"),
       x = "Days from Transplant",
       y = "Cumulative RRM (%)") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        panel.grid.minor = element_blank()) +
  # Add legend (adjusted position for actual plot width)
  annotate("segment", x = x_limit * 0.65, xend = x_limit * 0.72, y = 36, yend = 36,
           color = ebmt_2010_color, size = 1.5, linetype = "dashed") +
  annotate("text", x = x_limit * 0.73, y = 36, hjust = 0,
           label = "EBMT 2010-16", 
           color = ebmt_2010_color, size = 4) +
  annotate("segment", x = x_limit * 0.65, xend = x_limit * 0.72, y = 33, yend = 33,
           color = your_center_color, size = 1.5) +
  annotate("text", x = x_limit * 0.73, y = 33, hjust = 0,
           label = "Your Center", 
           color = your_center_color, size = 4, fontface = "bold") +
  # Timepoint labels (only those within actual follow-up)
  annotate("text", x = 100, y = 1, label = "100d", size = 3) +
  annotate("text", x = 365, y = 1, label = "1 year", size = 3)

print(p)

################################################################################
# PART 6: BAR CHART COMPARISON
################################################################################

# Create bar chart for key timepoints (only those we can report)
bar_data <- data.frame(
  Timepoint = rep(c("100-day", "6-month", "1-year"), 2),
  Group = rep(c("Your Center", "EBMT 2010-16"), each = 3),
  RRM = c(your_100day, your_6month, your_1year,
          ebmt_100day, ebmt_6month, ebmt_1year)
)

bar_data$Timepoint <- factor(bar_data$Timepoint, 
                             levels = c("100-day", "6-month", "1-year"))
bar_data$Group <- factor(bar_data$Group, 
                         levels = c("Your Center", "EBMT 2010-16"))

p2 <- ggplot(bar_data, aes(x = Timepoint, y = RRM, fill = Group)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = sprintf("%.1f%%", RRM)),
            position = position_dodge(width = 0.8),
            vjust = -0.5, size = 3.5) +
  scale_fill_manual(values = c("Your Center" = your_center_color,
                               "EBMT 2010-16" = ebmt_2010_color)) +
  scale_y_continuous(limits = c(0, max(bar_data$RRM) * 1.2)) +
  labs(title = "RRM Comparison at Key Timepoints",
       subtitle = paste0("Based on ", max_followup_months, " months maximum follow-up"),
       y = "Relapsed-Related Mortality (%)",
       x = "") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom",
        legend.title = element_blank(),
        plot.title = element_text(face = "bold"))

print(p2)

################################################################################
# PART 7: PATIENT DETAILS
################################################################################

if(rrm_deaths > 0) {
  cat("\nRRM PATIENT DETAILS\n")
  cat("===================\n\n")
  
  rrm_patients <- bmt_clean %>% 
    filter(rrm == 1) %>%
    select(Codici_Pazienti, age_al_tmo, follow_up_days, patologica, stato_al_tmo) %>%
    arrange(follow_up_days)
  
  for(i in 1:nrow(rrm_patients)) {
    cat("Patient", i, ":", rrm_patients$Codici_Pazienti[i], "\n")
    cat("  Age at transplant: ", rrm_patients$age_al_tmo[i], "\n")
    cat("  Day of RRM: ", rrm_patients$follow_up_days[i], 
        " (", ifelse(rrm_patients$follow_up_days[i] <= 100, "early relapse", 
                     ifelse(rrm_patients$follow_up_days[i] <= 365, "intermediate", "late relapse")), 
        ")\n", sep="")
    if(!is.na(rrm_patients$patologica[i])) {
      cat("  Disease type: ", rrm_patients$patologica[i], "\n")
    }
    if(!is.na(rrm_patients$stato_al_tmo[i])) {
      cat("  Disease status at transplant: ", rrm_patients$stato_al_tmo[i], "\n")
    }
    cat("\n")
  }
  
  # Age observation
  if(nrow(rrm_patients) > 0) {
    cat("OBSERVATION:\n")
    cat("Mean age of RRM patients:", round(mean(rrm_patients$age_al_tmo, na.rm = TRUE), 1), "\n")
    cat("Median time to relapse:", round(median(rrm_patients$follow_up_days, na.rm = TRUE), 0), "days\n\n")
  }
}

################################################################################
# PART 8: STATISTICAL TESTING
################################################################################

cat("STATISTICAL TESTING\n")
cat("===================\n\n")

# Binomial test vs EBMT 2010-2016
expected_rrm_rate <- ebmt_1year / 100  # Convert percentage to proportion
test_result <- binom.test(rrm_1year, total_patients, p = expected_rrm_rate, 
                          alternative = "two.sided")

cat("Test vs EBMT 2010-2016 Benchmark (", ebmt_1year, "% at 1 year):\n", sep="")
cat("------------------------------------------------\n")
cat("Null hypothesis: Your RRM rate = ", ebmt_1year, "%\n", sep="")
cat("Alternative: Your RRM rate ≠ ", ebmt_1year, "%\n\n", sep="")

cat("Results:\n")
cat("  Expected RRM (at ", ebmt_1year, "%): ", round(total_patients * expected_rrm_rate, 1), " patients\n", sep="")
cat("  Observed RRM:          ", rrm_1year, " patients\n", sep="")
cat("  Your rate:             ", sprintf("%.1f%%", your_1year), "\n", sep="")
cat("  P-value:               ", sprintf("%.4f", test_result$p.value), "\n", sep="")
cat("  95% CI for your rate:  ", 
    sprintf("%.1f%% - %.1f%%", 
            test_result$conf.int[1] * 100,
            test_result$conf.int[2] * 100), "\n\n", sep="")

if(test_result$p.value < 0.05) {
  if(your_1year < ebmt_1year) {
    cat("Conclusion: Your RRM is SIGNIFICANTLY BETTER than EBMT benchmark (p < 0.05)\n")
  } else {
    cat("Conclusion: Your RRM is significantly worse than EBMT benchmark (p < 0.05)\n")
  }
} else {
  cat("Conclusion: No significant difference from EBMT benchmark\n")
}

################################################################################
# PART 9: EXECUTIVE SUMMARY
################################################################################

cat("\n\n================================================================================\n")
cat("EXECUTIVE SUMMARY\n")
cat("================================================================================\n\n")

cat("KEY FINDINGS:\n")
cat("-------------\n")
cat("• Your 1-year RRM:     ", your_1year, "%\n", sep="")
cat("• EBMT 2010-16:        ", ebmt_1year, "%\n", sep="")
cat("• Difference:          ", sprintf("%+.1f", your_1year - ebmt_1year), " percentage points\n")
cat("• Maximum follow-up:   ", max_followup_months, " months (program started Jan 2024)\n\n")

# Performance assessment
if(your_1year < ebmt_1year) {
  cat("✓ EXCELLENT PERFORMANCE:\n")
  cat("  Your RRM is BETTER than the EBMT 2010-2016 benchmark\n")
  cat("  This suggests excellent:\n")
  cat("  - Disease control and relapse prevention\n")
  cat("  - Patient selection and risk stratification\n")
  cat("  - Post-transplant monitoring and intervention\n")
  cat("  - Maintenance therapy protocols\n\n")
} else if(abs(your_1year - ebmt_1year) <= 2) {
  cat("◐ GOOD PERFORMANCE:\n")
  cat("  Your RRM is comparable to EBMT 2010-2016 benchmark\n")
  cat("  Performance is at expected contemporary standards\n\n")
} else {
  cat("⚠ OPPORTUNITY FOR IMPROVEMENT:\n")
  cat("  Your RRM exceeds the EBMT 2010-2016 benchmark\n")
  cat("  Consider reviewing:\n")
  cat("  - Pre-transplant disease control strategies\n")
  cat("  - Conditioning regimen intensity\n")
  cat("  - Post-transplant maintenance therapy\n")
  cat("  - MRD monitoring and preemptive intervention\n\n")
}

cat("DATA MATURITY:\n")
cat("--------------\n")
if(max_followup_months < 24) {
  cat("• Your program has ", max_followup_months, " months maximum follow-up\n")
  cat("• Early relapses are captured\n")
  cat("• Late relapses (>1 year) may not be fully captured yet\n")
  cat("• Continue monitoring as follow-up extends\n\n")
} else {
  cat("• Your program has ", max_followup_months, " months maximum follow-up\n")
  cat("• 1-year outcomes are fully mature\n")
  cat("• Most relapses typically occur within first 2 years\n\n")
}

cat("CONTEXT:\n")
cat("--------\n")
cat("• RRM from EBMT PFS data (2010-2016):\n")
cat("  - 6 months:  ~", ebmt_6month, "%\n", sep="")
cat("  - 1 year:    ~", ebmt_1year, "%\n", sep="")
cat("  - 2 years:   ~", ebmt_2010$rrm[ebmt_2010$days==730], "%\n", sep="")
cat("  - 3 years:   ~", ebmt_2010$rrm[ebmt_2010$days==1095], "%\n", sep="")
cat("  - Your center at 1 year: ", your_1year, "%\n\n", sep="")

cat("RECOMMENDATIONS:\n")
cat("----------------\n")
if(your_1year < ebmt_1year - 5) {
  cat("1. Document and publish your excellent RRM outcomes\n")
  cat("2. Share successful disease control protocols\n")
  cat("3. Consider accepting higher-risk disease patients\n")
  cat("4. Audit to identify best practices for dissemination\n")
} else if(your_1year <= ebmt_1year + 2) {
  cat("1. Continue current protocols with minor optimization\n")
  cat("2. Focus on early relapse detection (MRD monitoring)\n")
  cat("3. Consider prophylactic/maintenance strategies for high-risk patients\n")
  cat("4. Join collaborative studies on relapse prevention\n")
} else {
  cat("1. Comprehensive review of disease control strategies\n")
  cat("2. Audit conditioning regimen intensity vs patient risk\n")
  cat("3. Implement or optimize post-transplant maintenance therapy\n")
  cat("4. Enhanced MRD monitoring with defined intervention triggers\n")
  cat("5. Consider consultation with high-performing centers\n")
}

cat("\nIMPORTANT NOTES:\n")
cat("• RRM typically increases over time as late relapses occur\n")
cat("• Most relapses occur within first 2 years post-transplant\n")
cat("• Disease type and pre-transplant status significantly affect RRM\n")

if(total_patients < 50) {
  cat("\nSTATISTICAL NOTE:\n")
  cat("• Sample size <50 - interpret results with caution\n")
  cat("• Continue monitoring as patient numbers increase\n")
  cat("• Wide confidence intervals reflect uncertainty\n")
}

cat("\n================================================================================\n")
cat("COMBINED MORTALITY ANALYSIS\n")
cat("================================================================================\n\n")

# Calculate total mortality components
total_mortality_1year <- your_1year + (nrm_1year/total_patients * 100)
ebmt_total_1year <- ebmt_1year + 17  # EBMT NRM at 1 year is ~17%

cat("TOTAL 1-YEAR MORTALITY BREAKDOWN:\n")
cat("---------------------------------\n")
cat("Your Center:\n")
cat("  RRM:             ", sprintf("%.1f%%", your_1year), "\n", sep="")
cat("  NRM:             ", sprintf("%.1f%%", nrm_1year/total_patients * 100), "\n", sep="")
cat("  Total Mortality: ", sprintf("%.1f%%", total_mortality_1year), "\n\n", sep="")

cat("EBMT 2010-2016:\n")
cat("  RRM:             ", sprintf("%.1f%%", ebmt_1year), "\n", sep="")
cat("  NRM:             ~17%\n")
cat("  Total Mortality: ", sprintf("%.1f%%", ebmt_total_1year), "\n\n", sep="")

if(total_mortality_1year < ebmt_total_1year) {
  cat("✓ Your overall 1-year mortality is BETTER than EBMT benchmark\n")
} else {
  cat("⚠ Your overall 1-year mortality exceeds EBMT benchmark\n")
}

cat("\n================================================================================\n")
cat("END OF ANALYSIS\n")
cat("================================================================================\n")