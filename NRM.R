################################################################################
# Non-Relapse Mortality (NRM) Analysis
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
cat("NON-RELAPSE MORTALITY (NRM) BENCHMARK ANALYSIS\n")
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
# PART 2: YOUR CENTER'S NRM ANALYSIS
################################################################################

cat("YOUR CENTER'S DATA SUMMARY\n")
cat("==========================\n\n")

# Basic statistics
total_patients <- nrow(bmt_clean)
total_deaths <- sum(bmt_clean$Status == 1, na.rm = TRUE)
nrm_deaths <- sum(bmt_clean$nrm == 1, na.rm = TRUE)
relapse_deaths <- sum(bmt_clean$rrm == 1, na.rm = TRUE)

cat("Patient Outcomes:\n")
cat("-----------------\n")
cat("Total patients:     ", total_patients, "\n")
cat("Alive:              ", total_patients - total_deaths, "\n")
cat("Total deaths:       ", total_deaths, "\n")
cat("  - NRM:            ", nrm_deaths, " (", sprintf("%.1f%%", nrm_deaths/total_patients*100), ")\n", sep="")
cat("  - Relapse:        ", relapse_deaths, " (", sprintf("%.1f%%", relapse_deaths/total_patients*100), ")\n", sep="")
cat("  - Other:          ", total_deaths - nrm_deaths - relapse_deaths, "\n\n")

# Calculate NRM at key timepoints (only those we can actually report)
nrm_30day <- sum(bmt_clean$nrm == 1 & bmt_clean$follow_up_days <= 30, na.rm = TRUE)
nrm_100day <- sum(bmt_clean$nrm == 1 & bmt_clean$follow_up_days <= 100, na.rm = TRUE)
nrm_6month <- sum(bmt_clean$nrm == 1 & bmt_clean$follow_up_days <= 183, na.rm = TRUE)
nrm_1year <- sum(bmt_clean$nrm == 1 & bmt_clean$follow_up_days <= 365, na.rm = TRUE)

cat("NRM Cumulative Incidence:\n")
cat("-------------------------\n")
cat("30-day NRM:   ", sprintf("%d/%d = %.1f%%", nrm_30day, total_patients, nrm_30day/total_patients * 100), "\n")
cat("100-day NRM:  ", sprintf("%d/%d = %.1f%%", nrm_100day, total_patients, nrm_100day/total_patients * 100), "\n")
cat("6-month NRM:  ", sprintf("%d/%d = %.1f%%", nrm_6month, total_patients, nrm_6month/total_patients * 100), "\n")
cat("1-year NRM:   ", sprintf("%d/%d = %.1f%%", nrm_1year, total_patients, nrm_1year/total_patients * 100), "\n")

# Only report 2-year if we have sufficient follow-up
if(max_followup >= 730) {
  nrm_2year <- sum(bmt_clean$nrm == 1 & bmt_clean$follow_up_days <= 730, na.rm = TRUE)
  cat("2-year NRM:   ", sprintf("%d/%d = %.1f%%", nrm_2year, total_patients, nrm_2year/total_patients * 100), "\n")
} else {
  cat("2-year NRM:   Not yet available (insufficient follow-up)\n")
}
cat("\n")

################################################################################
# PART 3: EBMT 2010-2016 BENCHMARK DATA
################################################################################

cat("EBMT 2010-2016 BENCHMARK (Green Line)\n")
cat("======================================\n")
cat("Registry data from 17,972 patients\n\n")

# EBMT 2010-2016 NRM data (digitized from green line)
ebmt_2010 <- data.frame(
  days = c(0, 91, 183, 274, 365, 456, 548, 730, 913, 1095),
  months = c(0, 3, 6, 9, 12, 15, 18, 24, 30, 36),
  nrm = c(0, 13, 15, 16, 17, 17.5, 18, 18.5, 19, 19.5)/100
)

cat("EBMT 2010-2016 NRM Rates:\n")
cat("-------------------------\n")
cat("30-day:   ~7%\n")
cat("100-day:  ~13%\n")
cat("6-month:  15%\n")
cat("1-year:   17%\n")
cat("2-year:   18.5%\n")
cat("3-year:   19.5%\n\n")

################################################################################
# PART 4: COMPARISON TO BENCHMARK
################################################################################

cat("COMPARISON: YOUR CENTER vs EBMT 2010-2016\n")
cat("==========================================\n\n")

your_30day <- round(nrm_30day/total_patients * 100, 1)
your_100day <- round(nrm_100day/total_patients * 100, 1)
your_6month <- round(nrm_6month/total_patients * 100, 1)
your_1year <- round(nrm_1year/total_patients * 100, 1)

# Create comparison table (only for timepoints we can report)
comparison <- data.frame(
  Timepoint = c("30-day", "100-day", "6-month", "1-year"),
  Your_Center = c(your_30day, your_100day, your_6month, your_1year),
  EBMT_2010 = c(7, 13, 15, 17),
  Difference = c(your_30day - 7, your_100day - 13, your_6month - 15, your_1year - 17)
)

print(comparison)

cat("\n\nKEY FINDING:\n")
cat("------------\n")
if(your_1year < 17) {
  cat("✓ EXCELLENT: Your 1-year NRM (", your_1year, "%) is BETTER than EBMT 2010-2016 (17%)\n", sep="")
  cat("  Difference: ", sprintf("%.1f", your_1year - 17), " percentage points\n", sep="")
} else if(your_1year == 17) {
  cat("◐ GOOD: Your 1-year NRM matches EBMT 2010-2016 benchmark (17%)\n")
} else {
  cat("⚠ ATTENTION: Your 1-year NRM (", your_1year, "%) exceeds EBMT 2010-2016 (17%)\n", sep="")
  cat("  Difference: +", sprintf("%.1f", your_1year - 17), " percentage points\n", sep="")
}

################################################################################
# PART 5: VISUALIZATION - CORRECTED TO ACTUAL FOLLOW-UP
################################################################################

cat("\n\nGENERATING VISUALIZATION...\n")
cat("Note: Plot limited to actual follow-up time (", max_followup_months, " months)\n\n")

# Create your center's NRM curve data
if(nrm_deaths > 0) {
  nrm_times <- c(0, sort(bmt_clean$follow_up_days[bmt_clean$nrm == 1]))
  nrm_cumulative <- numeric(length(nrm_times))
  for(i in 1:length(nrm_times)) {
    nrm_cumulative[i] <- sum(bmt_clean$nrm == 1 & 
                               bmt_clean$follow_up_days <= nrm_times[i]) / total_patients
  }
  plot_data <- data.frame(days = nrm_times, nrm = nrm_cumulative)
  
  # CORRECTED: Extend ONLY to actual maximum follow-up
  if(max(plot_data$days) < max_followup) {
    plot_data <- rbind(plot_data, 
                       data.frame(days = max_followup, nrm = max(plot_data$nrm)))
  }
} else {
  # If no NRM events, create flat line to actual follow-up
  plot_data <- data.frame(
    days = c(0, min(365, max_followup), max_followup), 
    nrm = c(0, 0, 0)
  )
}

# Limit EBMT data to what we can reasonably compare
ebmt_plot <- ebmt_2010[ebmt_2010$days <= max_followup + 90, ]  # Show slightly beyond for context

# CORRECTED: Set x-axis limit based on actual follow-up
x_limit <- ceiling(max_followup / 30) * 30  # Round up to nearest 30 days

# Create plot comparing to EBMT 2010-2016
p <- ggplot() +
  # EBMT 2010-2016 benchmark (only to reasonable comparison point)
  geom_line(data = ebmt_plot, aes(x = days, y = nrm * 100),
            color = ebmt_2010_color, size = 1.5, linetype = "dashed") +
  # Your center (only to actual follow-up)
  geom_step(data = plot_data, aes(x = days, y = nrm * 100),
            color = your_center_color, size = 1.5) +
  geom_point(data = plot_data[plot_data$days > 0,], 
             aes(x = days, y = nrm * 100),
             color = your_center_color, size = 3) +
  # Reference lines (only those within follow-up)
  geom_vline(xintercept = 100, linetype = "dotted", alpha = 0.3) +
  geom_vline(xintercept = 365, linetype = "dotted", alpha = 0.3) +
  # CORRECTED: X-axis limited to actual data
  scale_x_continuous(limits = c(0, x_limit), breaks = seq(0, x_limit, 90)) +
  scale_y_continuous(limits = c(0, 25), breaks = seq(0, 25, 5)) +
  labs(title = "Non-Relapse Mortality: Your Center vs EBMT 2010-2016",
       subtitle = paste0("Your Center (n=", total_patients, "): ", your_1year, "% at 1 year | ",
                         "EBMT 2010-16 (n=17,972): 17% at 1 year | ",
                         "Max follow-up: ", max_followup_months, " months"),
       x = "Days from Transplant",
       y = "Cumulative NRM (%)") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        panel.grid.minor = element_blank()) +
  # Add legend (adjusted position for actual plot width)
  annotate("segment", x = x_limit * 0.65, xend = x_limit * 0.72, y = 22, yend = 22,
           color = ebmt_2010_color, size = 1.5, linetype = "dashed") +
  annotate("text", x = x_limit * 0.73, y = 22, hjust = 0,
           label = "EBMT 2010-16", 
           color = ebmt_2010_color, size = 4) +
  annotate("segment", x = x_limit * 0.65, xend = x_limit * 0.72, y = 20, yend = 20,
           color = your_center_color, size = 1.5) +
  annotate("text", x = x_limit * 0.73, y = 20, hjust = 0,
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
  NRM = c(your_100day, your_6month, your_1year,
          13, 15, 17)
)

bar_data$Timepoint <- factor(bar_data$Timepoint, 
                             levels = c("100-day", "6-month", "1-year"))
bar_data$Group <- factor(bar_data$Group, 
                         levels = c("Your Center", "EBMT 2010-16"))

p2 <- ggplot(bar_data, aes(x = Timepoint, y = NRM, fill = Group)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = sprintf("%.1f%%", NRM)),
            position = position_dodge(width = 0.8),
            vjust = -0.5, size = 3.5) +
  scale_fill_manual(values = c("Your Center" = your_center_color,
                               "EBMT 2010-16" = ebmt_2010_color)) +
  scale_y_continuous(limits = c(0, max(bar_data$NRM) * 1.2)) +
  labs(title = "NRM Comparison at Key Timepoints",
       subtitle = paste0("Based on ", max_followup_months, " months maximum follow-up"),
       y = "Non-Relapse Mortality (%)",
       x = "") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom",
        legend.title = element_blank(),
        plot.title = element_text(face = "bold"))

print(p2)

################################################################################
# PART 7: PATIENT DETAILS
################################################################################

if(nrm_deaths > 0) {
  cat("\nNRM PATIENT DETAILS\n")
  cat("===================\n\n")
  
  nrm_patients <- bmt_clean %>% 
    filter(nrm == 1) %>%
    select(Codici_Pazienti, age_al_tmo, follow_up_days, tipo_dona, trans_ICU, sepsi) %>%
    arrange(follow_up_days)
  
  for(i in 1:nrow(nrm_patients)) {
    cat("Patient", i, ":", nrm_patients$Codici_Pazienti[i], "\n")
    cat("  Age at transplant: ", nrm_patients$age_al_tmo[i], "\n")
    cat("  Day of NRM: ", nrm_patients$follow_up_days[i], 
        " (", ifelse(nrm_patients$follow_up_days[i] <= 100, "early", "late"), ")\n", sep="")
    if(!is.na(nrm_patients$trans_ICU[i]) && nrm_patients$trans_ICU[i] == 1) {
      cat("  ICU admission: Yes\n")
    }
    if(!is.na(nrm_patients$sepsi[i]) && nrm_patients$sepsi[i] == 1) {
      cat("  Sepsis: Yes\n")
    }
    cat("\n")
  }
  
  # Age observation
  cat("OBSERVATION: All NRM patients were age", 
      min(nrm_patients$age_al_tmo), "or older\n")
  cat("Mean age of NRM patients:", round(mean(nrm_patients$age_al_tmo), 1), "\n\n")
}

################################################################################
# PART 8: STATISTICAL TESTING
################################################################################

cat("STATISTICAL TESTING\n")
cat("===================\n\n")

# Binomial test vs EBMT 2010-2016 (17% at 1 year)
test_result <- binom.test(nrm_1year, total_patients, p = 0.17, 
                          alternative = "two.sided")

cat("Test vs EBMT 2010-2016 Benchmark (17% at 1 year):\n")
cat("------------------------------------------------\n")
cat("Null hypothesis: Your NRM rate = 17%\n")
cat("Alternative: Your NRM rate ≠ 17%\n\n")

cat("Results:\n")
cat("  Expected NRM (at 17%): ", round(total_patients * 0.17, 1), " patients\n", sep="")
cat("  Observed NRM:          ", nrm_1year, " patients\n", sep="")
cat("  Your rate:             ", sprintf("%.1f%%", your_1year), "\n", sep="")
cat("  P-value:               ", sprintf("%.4f", test_result$p.value), "\n", sep="")
cat("  95% CI for your rate:  ", 
    sprintf("%.1f%% - %.1f%%", 
            test_result$conf.int[1] * 100,
            test_result$conf.int[2] * 100), "\n\n", sep="")

if(test_result$p.value < 0.05) {
  if(your_1year < 17) {
    cat("Conclusion: Your NRM is SIGNIFICANTLY BETTER than EBMT benchmark (p < 0.05)\n")
  } else {
    cat("Conclusion: Your NRM is significantly worse than EBMT benchmark (p < 0.05)\n")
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
cat("• Your 1-year NRM:     ", your_1year, "%\n", sep="")
cat("• EBMT 2010-16:        17%\n")
cat("• Difference:          ", sprintf("%+.1f", your_1year - 17), " percentage points\n")
cat("• Maximum follow-up:   ", max_followup_months, " months (program started Jan 2024)\n\n")

# Performance assessment
if(your_1year < 17) {
  cat("✓ EXCELLENT PERFORMANCE:\n")
  cat("  Your NRM is BETTER than the EBMT 2010-2016 benchmark\n")
  cat("  This suggests excellent:\n")
  cat("  - Infection prevention and management\n")
  cat("  - GVHD prophylaxis and treatment\n")
  cat("  - Overall supportive care\n\n")
} else if(your_1year == 17) {
  cat("◐ GOOD PERFORMANCE:\n")
  cat("  Your NRM matches the EBMT 2010-2016 benchmark\n")
  cat("  Performance is at expected contemporary standards\n\n")
} else {
  cat("⚠ OPPORTUNITY FOR IMPROVEMENT:\n")
  cat("  Your NRM exceeds the EBMT 2010-2016 benchmark\n")
  cat("  Consider reviewing:\n")
  cat("  - Early mortality causes\n")
  cat("  - Infection prevention protocols\n")
  cat("  - GVHD management strategies\n\n")
}

cat("DATA MATURITY:\n")
cat("--------------\n")
if(max_followup_months < 24) {
  cat("• Your program has ", max_followup_months, " months maximum follow-up\n")
  cat("• 1-year outcomes are mature for most patients\n")
  cat("• 2-year outcomes not yet available\n")
  cat("• Continue monitoring as follow-up extends\n\n")
} else {
  cat("• Your program has ", max_followup_months, " months maximum follow-up\n")
  cat("• 1-year outcomes are fully mature\n")
  cat("• 2-year outcomes becoming available\n\n")
}

cat("CONTEXT:\n")
cat("--------\n")
cat("• EBMT has shown steady NRM improvement over decades:\n")
cat("  - 1980-1989: ~28% at 1 year\n")
cat("  - 1990-1999: ~24% at 1 year\n")
cat("  - 2000-2009: ~20% at 1 year\n")
cat("  - 2010-2016: ~17% at 1 year\n")
cat("  - Your center: ", your_1year, "% at 1 year\n\n", sep="")

cat("RECOMMENDATIONS:\n")
cat("----------------\n")
if(your_1year < 17) {
  cat("1. Document and publish your excellent NRM outcomes\n")
  cat("2. Share successful supportive care protocols\n")
  cat("3. Consider accepting higher-risk patients\n")
  cat("4. Continue monitoring to ensure sustained performance\n")
} else if(your_1year <= 20) {
  cat("1. Review specific causes of NRM for targeted improvement\n")
  cat("2. Benchmark infection prevention against best practices\n")
  cat("3. Audit GVHD prophylaxis and management protocols\n")
  cat("4. Consider joining quality improvement initiatives\n")
} else {
  cat("1. Comprehensive review of all supportive care protocols\n")
  cat("2. External consultation or site visit recommended\n")
  cat("3. Focus on early (≤100 day) mortality reduction\n")
  cat("4. Implement rapid cycle quality improvement\n")
}

if(total_patients < 50) {
  cat("\nSTATISTICAL NOTE:\n")
  cat("• Sample size <50 - interpret results with caution\n")
  cat("• Continue monitoring as patient numbers increase\n")
  cat("• Wide confidence intervals reflect uncertainty\n")
}

cat("\n================================================================================\n")
cat("END OF ANALYSIS\n")
cat("================================================================================\n")