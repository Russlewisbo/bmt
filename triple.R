################################################################################
# BMT Dual Benchmark Survival Comparison - FIXED DATE HANDLING
# Your Center vs 2017-2022 vs EBMT 2010-2016
################################################################################

# Load required libraries
library(readxl)
library(survival)
library(survminer)
library(dplyr)
library(ggplot2)
library(tidyr)
library(gridExtra)
library(lubridate)  # Add this for better date handling

# Define color scheme
your_center_color <- "#E74C3C"      # Red for your center
benchmark_2017_color <- "#3498DB"    # Blue for 2017-2022
ebmt_2010_color <- "#27AE60"        # Green for EBMT 2010-2016 (matching their graph)

################################################################################
# PART 1: LOAD YOUR CENTER'S DATA WITH FIXED DATE HANDLING
################################################################################

cat("================================================================================\n")
cat("BMT SURVIVAL BENCHMARK COMPARISON\n")
cat("Your Center vs Contemporary (2017-2022) vs Historical (EBMT 2010-2016)\n")
cat("================================================================================\n\n")

# Read your center's data
bmt_data <- read_excel("martabmt.xlsx", sheet = "bmt_treviso_clean")

# Debug: Check the structure of date columns
cat("Checking date column formats...\n")
cat("data_triapaianto class:", class(bmt_data$data_triapaianto), "\n")
cat("Ultimo follow up class:", class(bmt_data$`Ultimo follow up`), "\n")
cat("Sample values:\n")
print(head(bmt_data$data_triapaianto, 5))
print(head(bmt_data$`Ultimo follow up`, 5))
cat("\n")

# Function to handle various date formats
convert_date <- function(x) {
  # If already a Date or POSIXct object
  if(inherits(x, "Date")) return(x)
  if(inherits(x, "POSIXct") || inherits(x, "POSIXlt")) return(as.Date(x))
  
  # If numeric (Excel date serial number)
  if(is.numeric(x)) {
    # Excel dates start from 1900-01-01 (Windows) or 1904-01-01 (Mac)
    # Try Windows first (more common)
    return(as.Date(x, origin = "1899-12-30"))
  }
  
  # If character, try multiple formats
  if(is.character(x)) {
    # Try various common date formats
    formats <- c(
      "%Y-%m-%d",      # ISO format
      "%d/%m/%Y",      # European format
      "%m/%d/%Y",      # US format
      "%d-%m-%Y",      # Alternative European
      "%Y/%m/%d",      # Alternative ISO
      "%d.%m.%Y",      # German format
      "%d %b %Y",      # 01 Jan 2023
      "%d %B %Y",      # 01 January 2023
      "%Y%m%d"         # No separators
    )
    
    for(fmt in formats) {
      result <- try(as.Date(x, format = fmt), silent = TRUE)
      if(!inherits(result, "try-error") && !all(is.na(result))) {
        # Check if most values parsed successfully
        if(sum(!is.na(result)) > length(x) * 0.5) {
          return(result)
        }
      }
    }
    
    # If nothing worked, try lubridate's smart parsing
    result <- try(lubridate::dmy(x), silent = TRUE)
    if(!inherits(result, "try-error")) return(as.Date(result))
    
    result <- try(lubridate::mdy(x), silent = TRUE)
    if(!inherits(result, "try-error")) return(as.Date(result))
    
    result <- try(lubridate::ymd(x), silent = TRUE)
    if(!inherits(result, "try-error")) return(as.Date(result))
  }
  
  # If all else fails, return NA
  warning("Could not parse dates. Returning NA values.")
  return(rep(NA, length(x)))
}

# Convert dates with error handling
bmt_data$data_triapaianto <- convert_date(bmt_data$data_triapaianto)
bmt_data$`Ultimo follow up` <- convert_date(bmt_data$`Ultimo follow up`)

# Check if conversion was successful
cat("After conversion:\n")
cat("Transplant dates - NA count:", sum(is.na(bmt_data$data_triapaianto)), "out of", nrow(bmt_data), "\n")
cat("Follow-up dates - NA count:", sum(is.na(bmt_data$`Ultimo follow up`)), "out of", nrow(bmt_data), "\n")
cat("Date range: ", as.character(range(bmt_data$data_triapaianto, na.rm = TRUE)), "\n\n")

# Calculate survival time
bmt_data$survival_days <- as.numeric(
  difftime(bmt_data$`Ultimo follow up`, 
           bmt_data$data_triapaianto, 
           units = "days")
)

# Clean data - remove records with missing essential data
bmt_clean <- bmt_data %>%
  filter(!is.na(data_triapaianto) & 
           !is.na(`Ultimo follow up`) &
           !is.na(survival_days) & 
           !is.na(Status) &
           survival_days >= 0)  # Remove negative survival times

# Check for any issues
if(nrow(bmt_clean) == 0) {
  stop("No valid data after cleaning. Please check date formats in your Excel file.")
}

if(nrow(bmt_clean) < nrow(bmt_data) * 0.5) {
  warning(paste("More than 50% of data removed during cleaning.",
                "Original:", nrow(bmt_data), "Clean:", nrow(bmt_clean)))
}

# Statistics
max_followup <- max(bmt_clean$survival_days, na.rm = TRUE)
median_followup <- median(bmt_clean$survival_days, na.rm = TRUE)

cat("DATA SUMMARY:\n")
cat("=============\n\n")
cat("YOUR CENTER:\n")
cat("- Total patients (after cleaning): ", nrow(bmt_clean), "\n")
cat("- Removed during cleaning: ", nrow(bmt_data) - nrow(bmt_clean), "\n")
cat("- Total deaths: ", sum(bmt_clean$Status == 1), "\n")
cat("- Deaths within 1 year: ", sum(bmt_clean$Status == 1 & bmt_clean$survival_days <= 365), "\n")
cat("- Median follow-up: ", round(median_followup, 0), " days (", 
    round(median_followup/365.25, 1), " years)\n")
cat("- Max follow-up: ", round(max_followup, 0), " days (", 
    round(max_followup/365.25, 1), " years)\n\n")

# Create Kaplan-Meier for your center
km_your_center <- survfit(Surv(survival_days, Status) ~ 1, data = bmt_clean)

################################################################################
# PART 2: DEFINE BENCHMARK DATA
################################################################################

# 2017-2022 Benchmark (from previous analysis - 71% at 1 year)
benchmark_2017 <- data.frame(
  days = c(0, 91, 183, 274, 365, 548, 730, 913, 1095),
  months = c(0, 3, 6, 9, 12, 18, 24, 30, 36),
  survival = c(100, 87, 78, 74, 71, 67, 64, 62, 60)/100,
  n = 51241
)

# EBMT 2010-2016 Data (Green line from the EBMT registry graph)
ebmt_2010 <- data.frame(
  days = c(0, 91, 183, 274, 365, 456, 548, 639, 730, 821, 913, 1004, 1095),
  months = c(0, 3, 6, 9, 12, 15, 18, 21, 24, 27, 30, 33, 36),
  survival = c(100, 88, 80, 76, 72, 69, 66, 64, 62, 60, 59, 58, 57)/100,
  n = 17972
)

cat("BENCHMARK DATA:\n")
cat("================\n")
cat("1. EBMT 2010-2016 (Historical):\n")
cat("   - 1-year survival: 72%\n")
cat("   - 2-year survival: 62%\n")
cat("   - 3-year survival: 57%\n")
cat("   - Sample size: 17,972 patients\n\n")

cat("2. 2017-2022 (Contemporary):\n")
cat("   - 1-year survival: 71%\n")
cat("   - 2-year survival: 64%\n")
cat("   - 3-year survival: 60%\n")
cat("   - Sample size: 51,241 patients\n\n")

################################################################################
# PART 3: CREATE COMPARISON TABLE
################################################################################

# Define key time points
time_points_days <- c(30, 90, 180, 365, 450, 548, 730, 1095)
time_labels <- c("1 month", "3 months", "6 months", "1 year", 
                 "15 months", "1.5 years", "2 years", "3 years")

# Extract your center's survival
your_center_surv <- summary(km_your_center, times = time_points_days, extend = TRUE)

# Create comparison table
comparison_df <- data.frame(
  Time = time_labels,
  Days = time_points_days,
  Your_Center = NA,
  Your_CI_Lower = NA,
  Your_CI_Upper = NA,
  EBMT_2010_16 = NA,
  Benchmark_2017_22 = NA,
  Diff_vs_EBMT = NA,
  Diff_vs_2017 = NA
)

# Fill in your center's data
for(i in 1:length(time_points_days)) {
  if(time_points_days[i] <= max_followup) {
    idx <- which.min(abs(your_center_surv$time - time_points_days[i]))
    if(length(idx) > 0) {
      comparison_df$Your_Center[i] <- round(your_center_surv$surv[idx] * 100, 1)
      comparison_df$Your_CI_Lower[i] <- round(your_center_surv$lower[idx] * 100, 1)
      comparison_df$Your_CI_Upper[i] <- round(your_center_surv$upper[idx] * 100, 1)
    }
  }
}

# Interpolate benchmark data
interpolate_survival <- function(data, time_col, surv_col, target_time) {
  if(target_time > max(data[[time_col]])) return(NA)
  if(target_time < min(data[[time_col]])) return(100)
  
  idx_lower <- max(which(data[[time_col]] <= target_time))
  idx_upper <- min(which(data[[time_col]] >= target_time))
  
  if(idx_lower == idx_upper) {
    return(round(data[[surv_col]][idx_lower] * 100, 1))
  }
  
  x1 <- data[[time_col]][idx_lower]
  x2 <- data[[time_col]][idx_upper]
  y1 <- data[[surv_col]][idx_lower]
  y2 <- data[[surv_col]][idx_upper]
  
  interpolated <- y1 + (y2 - y1) * (target_time - x1) / (x2 - x1)
  return(round(interpolated * 100, 1))
}

# Fill in benchmark data
for(i in 1:nrow(comparison_df)) {
  comparison_df$EBMT_2010_16[i] <- interpolate_survival(
    ebmt_2010, "days", "survival", time_points_days[i])
  comparison_df$Benchmark_2017_22[i] <- interpolate_survival(
    benchmark_2017, "days", "survival", time_points_days[i])
  
  # Calculate differences
  if(!is.na(comparison_df$Your_Center[i])) {
    if(!is.na(comparison_df$EBMT_2010_16[i])) {
      comparison_df$Diff_vs_EBMT[i] <- sprintf("%+.1f", 
                                               comparison_df$Your_Center[i] - comparison_df$EBMT_2010_16[i])
    }
    if(!is.na(comparison_df$Benchmark_2017_22[i])) {
      comparison_df$Diff_vs_2017[i] <- sprintf("%+.1f", 
                                               comparison_df$Your_Center[i] - comparison_df$Benchmark_2017_22[i])
    }
  }
}

cat("SURVIVAL COMPARISON TABLE (%):\n")
cat("===============================\n")
print(comparison_df, row.names = FALSE)

################################################################################
# Continue with the rest of the analysis...
# (Parts 4-9 remain the same as in the original script)
################################################################################

################################################################################
# PART 4: PERFORMANCE ANALYSIS AT 1 YEAR
################################################################################

cat("\n\n1-YEAR SURVIVAL FOCUS:\n")
cat("======================\n")

# Extract 1-year values
idx_1year <- which(comparison_df$Days == 365)
your_1year <- comparison_df$Your_Center[idx_1year]
ebmt_1year <- comparison_df$EBMT_2010_16[idx_1year]
bench_2017_1year <- comparison_df$Benchmark_2017_22[idx_1year]

if(!is.na(your_1year)) {
  cat("\nSurvival Rates:\n")
  cat("- Your Center:        ", sprintf("%.1f%%", your_1year), 
      " (95% CI: ", comparison_df$Your_CI_Lower[idx_1year], "-",
      comparison_df$Your_CI_Upper[idx_1year], "%)\n", sep="")
  cat("- EBMT 2010-2016:     ", sprintf("%.1f%%", ebmt_1year), "\n")
  cat("- 2017-2022 Benchmark: ", sprintf("%.1f%%", bench_2017_1year), "\n\n")
  
  cat("Performance Gaps:\n")
  cat("- vs EBMT 2010-2016:   ", sprintf("%+.1f", your_1year - ebmt_1year), 
      " percentage points\n")
  cat("- vs 2017-2022:        ", sprintf("%+.1f", your_1year - bench_2017_1year), 
      " percentage points\n\n")
  
  # Classify performance
  if(your_1year >= max(ebmt_1year, bench_2017_1year)) {
    cat("→ EXCEPTIONAL: Your center meets or exceeds both benchmarks!\n")
  } else if(your_1year >= min(ebmt_1year, bench_2017_1year)) {
    cat("→ GOOD: Your center falls between the two benchmarks.\n")
  } else {
    cat("→ OPPORTUNITY: Your center is below both benchmarks.\n")
  }
}

################################################################################
# PART 5: MAIN COMPARISON PLOT
################################################################################

cat("\n\nGENERATING VISUALIZATIONS...\n")
cat("============================\n")

# Prepare data for plotting
km_data <- data.frame(
  days = km_your_center$time,
  survival = km_your_center$surv,
  lower = km_your_center$lower,
  upper = km_your_center$upper
)

# Limit plot to 3 years
plot_limit <- min(1095, ceiling(max_followup/30)*30)

# Main comparison plot
p1 <- ggplot() +
  # EBMT 2010-2016
  geom_line(data = ebmt_2010[ebmt_2010$days <= plot_limit,],
            aes(x = days, y = survival),
            color = ebmt_2010_color, size = 1.5, linetype = "solid") +
  # 2017-2022 Benchmark
  geom_line(data = benchmark_2017[benchmark_2017$days <= plot_limit,],
            aes(x = days, y = survival),
            color = benchmark_2017_color, size = 1.5, linetype = "dashed") +
  # Your center with confidence band
  geom_step(data = km_data[km_data$days <= plot_limit,],
            aes(x = days, y = survival),
            color = your_center_color, size = 1.5) +
  geom_ribbon(data = km_data[km_data$days <= plot_limit,],
              aes(x = days, ymin = lower, ymax = upper),
              fill = your_center_color, alpha = 0.2) +
  # Mark key time points
  geom_vline(xintercept = 365, linetype = "dotted", alpha = 0.3) +
  geom_vline(xintercept = 730, linetype = "dotted", alpha = 0.3) +
  # Labels
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.1),
                     labels = scales::percent) +
  scale_x_continuous(limits = c(0, plot_limit),
                     breaks = seq(0, plot_limit, by = 180)) +
  labs(title = "Survival Curve Comparison",
       subtitle = paste0("Your Center (n=", nrow(bmt_clean), 
                         ") vs EBMT 2010-16 (n=17,972) vs 2017-22 (n=51,241)"),
       x = "Days from Transplant",
       y = "Overall Survival") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(size = 14, face = "bold"),
        panel.grid.minor = element_blank()) +
  # Add legend
  annotate("segment", x = plot_limit * 0.65, xend = plot_limit * 0.70, 
           y = 0.90, yend = 0.90, color = your_center_color, size = 1.5) +
  annotate("text", x = plot_limit * 0.72, y = 0.90,
           label = paste0("Your Center (", your_1year, "% at 1yr)"), 
           hjust = 0, size = 4) +
  annotate("segment", x = plot_limit * 0.65, xend = plot_limit * 0.70, 
           y = 0.85, yend = 0.85, color = ebmt_2010_color, size = 1.5) +
  annotate("text", x = plot_limit * 0.72, y = 0.85,
           label = "EBMT 2010-16 (72% at 1yr)", 
           hjust = 0, size = 4) +
  annotate("segment", x = plot_limit * 0.65, xend = plot_limit * 0.70, 
           y = 0.80, yend = 0.80, color = benchmark_2017_color, 
           size = 1.5, linetype = "dashed") +
  annotate("text", x = plot_limit * 0.72, y = 0.80,
           label = "2017-2022 (71% at 1yr)", 
           hjust = 0, size = 4) +
  # Time labels
  annotate("text", x = 365, y = 0.05, label = "1 Year", size = 3) +
  annotate("text", x = 730, y = 0.05, label = "2 Years", size = 3)

print(p1)

################################################################################
# PART 6: BAR CHART AT KEY MILESTONES
################################################################################

# Prepare data for bar chart
bar_data <- comparison_df %>%
  filter(Days %in% c(90, 365, 730) & !is.na(Your_Center)) %>%
  select(Time, Your_Center, EBMT_2010_16, Benchmark_2017_22) %>%
  pivot_longer(cols = -Time, names_to = "Group", values_to = "Survival") %>%
  filter(!is.na(Survival)) %>%
  mutate(Group = factor(Group, 
                        levels = c("Your_Center", "EBMT_2010_16", "Benchmark_2017_22"),
                        labels = c("Your Center", "EBMT 2010-16", "2017-2022")))

p2 <- ggplot(bar_data, aes(x = Time, y = Survival, fill = Group)) +
  geom_col(position = position_dodge(width = 0.9), width = 0.8) +
  geom_text(aes(label = sprintf("%.0f%%", Survival)),
            position = position_dodge(width = 0.9),
            vjust = -0.5, size = 3) +
  scale_fill_manual(values = c("Your Center" = your_center_color,
                               "EBMT 2010-16" = ebmt_2010_color,
                               "2017-2022" = benchmark_2017_color)) +
  scale_y_continuous(limits = c(0, 110), breaks = seq(0, 100, 20)) +
  labs(title = "Survival Rates at Key Milestones",
       y = "Survival Rate (%)",
       x = "") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(size = 14, face = "bold"),
        legend.position = "bottom",
        legend.title = element_blank())

print(p2)

################################################################################
# PART 7: PERFORMANCE GAP PLOT
################################################################################

# Calculate gaps at 1 year
if(!is.na(your_1year)) {
  gap_data <- data.frame(
    Benchmark = c("EBMT\n2010-2016", "2017-2022\nBenchmark"),
    Gap = c(your_1year - ebmt_1year, your_1year - bench_2017_1year)
  )
  
  gap_data$Color <- ifelse(gap_data$Gap >= 0, "Better", "Worse")
  
  p3 <- ggplot(gap_data, aes(x = Benchmark, y = Gap, fill = Color)) +
    geom_col(width = 0.5) +
    geom_hline(yintercept = 0, linetype = "solid", size = 1) +
    geom_text(aes(label = sprintf("%+.1f%%", Gap)),
              vjust = ifelse(gap_data$Gap >= 0, -0.5, 1.5),
              size = 5, fontface = "bold") +
    scale_fill_manual(values = c("Better" = "#27AE60", "Worse" = "#E74C3C")) +
    scale_y_continuous(limits = c(min(gap_data$Gap, -10) - 5, 
                                  max(gap_data$Gap, 10) + 5)) +
    labs(title = "Your Center's 1-Year Survival Performance",
         subtitle = "Difference from Benchmarks",
         y = "Difference in Survival (%)",
         x = "") +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(size = 14, face = "bold"),
          legend.position = "none",
          axis.text.x = element_text(size = 11, face = "bold"))
  
  print(p3)
}

################################################################################
# PART 8: STATISTICAL TESTING
################################################################################

cat("\n\nSTATISTICAL SIGNIFICANCE TESTING:\n")
cat("==================================\n")

# Prepare for tests at 1 year
n_patients <- nrow(bmt_clean)
n_deaths_1year <- sum(bmt_clean$Status == 1 & bmt_clean$survival_days <= 365)
n_survivors_1year <- n_patients - n_deaths_1year
observed_survival <- n_survivors_1year / n_patients

cat("\nYour Center's 1-Year Outcomes:\n")
cat("- Patients at risk: ", n_patients, "\n")
cat("- Deaths within 1 year: ", n_deaths_1year, "\n")
cat("- Survivors at 1 year: ", n_survivors_1year, "\n")
cat("- Observed survival: ", sprintf("%.1f%%", observed_survival * 100), "\n\n")

# Test against EBMT 2010-2016
if(!is.na(ebmt_1year)) {
  test_ebmt <- binom.test(
    x = n_survivors_1year,
    n = n_patients,
    p = ebmt_1year/100,
    alternative = "two.sided"
  )
  
  cat("Test vs EBMT 2010-2016 (72%):\n")
  cat("- Expected survivors: ", round(n_patients * ebmt_1year/100, 1), "\n")
  cat("- Observed survivors: ", n_survivors_1year, "\n")
  cat("- P-value: ", sprintf("%.4f", test_ebmt$p.value), "\n")
  if(test_ebmt$p.value < 0.05) {
    cat("- Result: Statistically significant difference\n\n")
  } else {
    cat("- Result: No significant difference\n\n")
  }
}

# Test against 2017-2022
if(!is.na(bench_2017_1year)) {
  test_2017 <- binom.test(
    x = n_survivors_1year,
    n = n_patients,
    p = bench_2017_1year/100,
    alternative = "two.sided"
  )
  
  cat("Test vs 2017-2022 (71%):\n")
  cat("- Expected survivors: ", round(n_patients * bench_2017_1year/100, 1), "\n")
  cat("- Observed survivors: ", n_survivors_1year, "\n")
  cat("- P-value: ", sprintf("%.4f", test_2017$p.value), "\n")
  if(test_2017$p.value < 0.05) {
    cat("- Result: Statistically significant difference\n\n")
  } else {
    cat("- Result: No significant difference\n\n")
  }
}

################################################################################
# PART 9: EXECUTIVE SUMMARY
################################################################################

cat("\n================================================================================\n")
cat("EXECUTIVE SUMMARY\n")
cat("================================================================================\n\n")

cat("KEY FINDINGS:\n")
cat("-------------\n")

# Summary based on performance
if(!is.na(your_1year)) {
  if(n_deaths_1year == 0) {
    cat("✓ EXCEPTIONAL: Zero deaths within 1 year (100% survival)\n")
    cat("  - This exceeds EBMT 2010-16 by 28 percentage points\n")
    cat("  - This exceeds 2017-22 benchmark by 29 percentage points\n\n")
  } else if(your_1year >= max(ebmt_1year, bench_2017_1year)) {
    cat("✓ EXCELLENT: Your center exceeds both benchmarks\n")
    cat("  - Above historical EBMT standard\n")
    cat("  - Above contemporary benchmark\n\n")
  } else if(your_1year >= min(ebmt_1year, bench_2017_1year)) {
    cat("◐ GOOD: Your center performs between benchmarks\n")
    cat("  - Consider which benchmark is more relevant for your patient mix\n\n")
  } else {
    cat("⚠ ATTENTION: Your center is below both benchmarks\n")
    cat("  - Opportunity for quality improvement\n\n")
  }
}

cat("CONTEXT:\n")
cat("--------\n")
cat("• EBMT 2010-2016 represents European registry data with 17,972 patients\n")
cat("• 2017-2022 represents contemporary outcomes with 51,241 patients\n")
cat("• The similarity between EBMT 2010-16 (72%) and 2017-22 (71%) suggests:\n")
cat("  - Consistent high-quality outcomes over the past decade\n")
cat("  - Possible plateau in survival improvements\n")
cat("  - Different patient populations or selection criteria\n\n")

if(n_patients < 50) {
  cat("STATISTICAL CONSIDERATION:\n")
  cat("--------------------------\n")
  cat("⚠ Your center has <50 patients\n")
  cat("  - Wide confidence intervals reflect uncertainty\n")
  cat("  - Results may change substantially with additional patients\n")
  cat("  - Consider accumulating more data before drawing firm conclusions\n\n")
}

cat("RECOMMENDATIONS:\n")
cat("----------------\n")

if(!is.na(your_1year)) {
  if(your_1year >= 72) {
    cat("1. Your outcomes meet or exceed best practice standards\n")
    cat("2. Document and share successful protocols\n")
    cat("3. Consider publishing your results\n")
    cat("4. Mentor other centers to improve overall outcomes\n")
  } else if(your_1year >= 65) {
    cat("1. Your outcomes are respectable but have room for improvement\n")
    cat("2. Review protocols from centers achieving >70% survival\n")
    cat("3. Focus on early mortality (first 100 days) reduction\n")
    cat("4. Consider joining quality improvement collaboratives\n")
  } else {
    cat("1. Significant opportunity for improvement exists\n")
    cat("2. Comprehensive review of all protocols recommended\n")
    cat("3. Consider external consultation or site visit\n")
    cat("4. Focus on both patient selection and management protocols\n")
  }
}

cat("\n\nHISTORICAL PERSPECTIVE:\n")
cat("------------------------\n")
cat("BMT 1-year survival has improved dramatically over decades:\n")
cat("• 1980-1989: ~55%\n")
cat("• 1990-1999: ~60%\n")
cat("• 2000-2009: ~68%\n")
cat("• 2010-2016: ~72%\n")
cat("• 2017-2022: ~71%\n")
cat("\nYour center's performance should be viewed in this context of\n")
cat("continuous improvement in the field.\n")

cat("\n================================================================================\n")
cat("END OF ANALYSIS\n")
cat("================================================================================\n")