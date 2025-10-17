################################################################################
# BMT Survival Curve Comparison
# Your Center vs 2017-2022 Benchmark
################################################################################

# Load required libraries
library(readxl)
library(survival)
library(survminer)
library(dplyr)
library(ggplot2)
library(tidyr)
library(gridExtra)

# Define color scheme
your_center_color <- "#E74C3C"  # Red
benchmark_color <- "#27AE60"     # Green (matching the graph)

################################################################################
# PART 1: PREPARE YOUR CENTER'S DATA
################################################################################

cat("================================================================================\n")
cat("BMT SURVIVAL COMPARISON: YOUR CENTER vs 2017-2022 BENCHMARK\n")
cat("================================================================================\n\n")

# Read your center's data
bmt_data <- read_excel("martabmt.xlsx", sheet = "bmt_treviso_clean")

# Convert dates
bmt_data$data_triapaianto <- as.Date(bmt_data$data_triapaianto)
bmt_data$`Ultimo follow up` <- as.Date(bmt_data$`Ultimo follow up`)

# Calculate survival time in days
bmt_data$survival_days <- as.numeric(
  difftime(bmt_data$`Ultimo follow up`, 
           bmt_data$data_triapaianto, 
           units = "days")
)

# Clean data - remove missing
bmt_clean <- bmt_data %>%
  filter(!is.na(data_triapaianto) & !is.na(survival_days) & !is.na(Status))

# Calculate maximum follow-up for your center
max_followup <- max(bmt_clean$survival_days, na.rm = TRUE)
median_followup <- median(bmt_clean$survival_days, na.rm = TRUE)

cat("YOUR CENTER'S DATA SUMMARY:\n")
cat("---------------------------\n")
cat("Total patients:", nrow(bmt_clean), "\n")
cat("Total deaths:", sum(bmt_clean$Status == 1), "\n")
cat("Median follow-up:", round(median_followup, 0), "days (", 
    round(median_followup/365.25, 1), "years)\n")
cat("Maximum follow-up:", round(max_followup, 0), "days (", 
    round(max_followup/365.25, 1), "years)\n\n")

################################################################################
# PART 2: CREATE SURVIVAL CURVES
################################################################################

# Create Kaplan-Meier for your center (uncensored)
km_your_center <- survfit(Surv(survival_days, Status) ~ 1, data = bmt_clean)

# 2017-2022 Benchmark data (corrected with 71% at 1 year)
benchmark_data <- data.frame(
  days = c(0, 91, 183, 274, 365, 548, 730, 913, 1095, 1278, 1460, 1643, 1825),
  years = c(0, 0.25, 0.5, 0.75, 1, 1.5, 2, 2.5, 3, 3.5, 4, 4.5, 5),
  survival = c(100, 87, 78, 74, 71, 67, 64, 62, 60, 58, 57, 56, 55)/100,
  lower = NA,  # Will calculate approximate CI
  upper = NA,
  n_risk = 51241  # Starting number
)

# Calculate approximate CI for benchmark (using normal approximation)
for(i in 1:nrow(benchmark_data)) {
  se <- sqrt((benchmark_data$survival[i] * (1 - benchmark_data$survival[i])) / 51241)
  benchmark_data$lower[i] <- max(0, benchmark_data$survival[i] - 1.96 * se)
  benchmark_data$upper[i] <- min(1, benchmark_data$survival[i] + 1.96 * se)
}

################################################################################
# PART 3: EXTRACT KEY TIME POINTS FOR COMPARISON
################################################################################

# Define comparison time points (in days)
time_points <- c(30, 90, 180, 365, 450, 548, 730)
time_labels <- c("30 days", "3 months", "6 months", "1 year", "450 days", "1.5 years", "2 years")

# Extract survival estimates for your center
your_center_surv <- summary(km_your_center, times = time_points, extend = TRUE)

# Create comparison table
comparison_table <- data.frame(
  Time = time_labels,
  Days = time_points,
  Your_Center_Surv = NA,
  Your_Center_Lower = NA,
  Your_Center_Upper = NA,
  Your_Center_Events = NA,
  Your_Center_At_Risk = NA,
  Benchmark_Surv = NA,
  Difference = NA
)

# Fill in your center's data
for(i in 1:length(time_points)) {
  if(time_points[i] <= max_followup) {
    idx <- which.min(abs(your_center_surv$time - time_points[i]))
    if(length(idx) > 0 && abs(your_center_surv$time[idx] - time_points[i]) <= 30) {
      comparison_table$Your_Center_Surv[i] <- round(your_center_surv$surv[idx] * 100, 1)
      comparison_table$Your_Center_Lower[i] <- round(your_center_surv$lower[idx] * 100, 1)
      comparison_table$Your_Center_Upper[i] <- round(your_center_surv$upper[idx] * 100, 1)
      comparison_table$Your_Center_At_Risk[i] <- your_center_surv$n.risk[idx]
      comparison_table$Your_Center_Events[i] <- sum(bmt_clean$Status == 1 & 
                                                      bmt_clean$survival_days <= time_points[i])
    }
  }
}

# Fill in benchmark data (interpolate where needed)
for(i in 1:length(time_points)) {
  # Find closest benchmark time point
  if(time_points[i] <= 1825) {  # Within benchmark follow-up
    # Linear interpolation
    idx_lower <- max(which(benchmark_data$days <= time_points[i]))
    idx_upper <- min(which(benchmark_data$days >= time_points[i]))
    
    if(idx_lower == idx_upper) {
      comparison_table$Benchmark_Surv[i] <- round(benchmark_data$survival[idx_lower] * 100, 1)
    } else {
      # Interpolate
      x1 <- benchmark_data$days[idx_lower]
      x2 <- benchmark_data$days[idx_upper]
      y1 <- benchmark_data$survival[idx_lower]
      y2 <- benchmark_data$survival[idx_upper]
      
      interpolated <- y1 + (y2 - y1) * (time_points[i] - x1) / (x2 - x1)
      comparison_table$Benchmark_Surv[i] <- round(interpolated * 100, 1)
    }
  }
}

# Calculate differences
comparison_table$Difference <- ifelse(
  !is.na(comparison_table$Your_Center_Surv) & !is.na(comparison_table$Benchmark_Surv),
  paste0("+", round(comparison_table$Your_Center_Surv - comparison_table$Benchmark_Surv, 1), "%"),
  NA
)

cat("SURVIVAL COMPARISON AT KEY TIME POINTS:\n")
cat("========================================\n")
print(comparison_table, row.names = FALSE)

################################################################################
# PART 4: STATISTICAL TESTS AT MULTIPLE TIME POINTS
################################################################################

cat("\n\nSTATISTICAL SIGNIFICANCE TESTS:\n")
cat("================================\n")

# Test at each time point where we have data
for(i in 1:nrow(comparison_table)) {
  if(!is.na(comparison_table$Your_Center_Surv[i]) & 
     !is.na(comparison_table$Benchmark_Surv[i]) &
     time_points[i] <= max_followup) {
    
    # Number at risk and events for your center at this time
    n_risk <- comparison_table$Your_Center_At_Risk[i]
    n_events <- comparison_table$Your_Center_Events[i]
    n_survivors <- n_risk - n_events
    
    # Binomial test comparing to benchmark
    if(n_risk > 0) {
      binom_test <- binom.test(
        x = round(n_risk * (comparison_table$Your_Center_Surv[i]/100)),
        n = n_risk,
        p = comparison_table$Benchmark_Surv[i]/100,
        alternative = "two.sided"
      )
      
      cat("\n", comparison_table$Time[i], ":\n", sep = "")
      cat("  Your Center: ", comparison_table$Your_Center_Surv[i], "%", sep = "")
      cat(" vs Benchmark: ", comparison_table$Benchmark_Surv[i], "%\n", sep = "")
      cat("  P-value: ", sprintf("%.4f", binom_test$p.value), sep = "")
      
      if(binom_test$p.value < 0.05) {
        cat(" (Significant)\n")
      } else {
        cat(" (Not significant)\n")
      }
    }
  }
}

################################################################################
# PART 5: CREATE COMPARISON VISUALIZATIONS
################################################################################

cat("\n\nGENERATING VISUALIZATIONS...\n")
cat("============================\n")

# Prepare data for plotting
# Your center's KM data
km_data <- data.frame(
  days = km_your_center$time,
  survival = km_your_center$surv,
  lower = km_your_center$lower,
  upper = km_your_center$upper,
  n.risk = km_your_center$n.risk,
  n.event = km_your_center$n.event
)

# Limit plot to reasonable follow-up (min of 730 days or your max follow-up)
plot_limit <- min(730, ceiling(max_followup/30)*30)

# PLOT 1: Overlaid survival curves
p1 <- ggplot() +
  # Benchmark curve
  geom_line(data = benchmark_data[benchmark_data$days <= plot_limit,], 
            aes(x = days, y = survival), 
            color = benchmark_color, size = 1.5, alpha = 0.8) +
  # Benchmark confidence band (subtle)
  geom_ribbon(data = benchmark_data[benchmark_data$days <= plot_limit,],
              aes(x = days, ymin = lower, ymax = upper),
              fill = benchmark_color, alpha = 0.1) +
  # Your center's curve
  geom_step(data = km_data[km_data$days <= plot_limit,], 
            aes(x = days, y = survival), 
            color = your_center_color, size = 1.5) +
  # Your center's confidence band
  geom_ribbon(data = km_data[km_data$days <= plot_limit,],
              aes(x = days, ymin = lower, ymax = upper),
              fill = your_center_color, alpha = 0.2) +
  # Mark key time points
  geom_vline(xintercept = 365, linetype = "dashed", alpha = 0.3) +
  geom_vline(xintercept = 450, linetype = "dashed", alpha = 0.3) +
  # Labels
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.1), 
                     labels = scales::percent) +
  scale_x_continuous(limits = c(0, plot_limit), 
                     breaks = seq(0, plot_limit, by = ifelse(plot_limit > 500, 90, 60))) +
  labs(title = "Survival Comparison: Your Center vs 2017-2022 Benchmark",
       subtitle = paste0("Your Center (n=", nrow(bmt_clean), 
                         ") vs Benchmark (n=51,241)"),
       x = "Days from Transplant",
       y = "Survival Probability") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    panel.grid.minor = element_blank()
  ) +
  # Add legend
  annotate("text", x = plot_limit * 0.7, y = 0.3,
           label = "Your Center", color = your_center_color, 
           size = 5, fontface = "bold") +
  annotate("text", x = plot_limit * 0.7, y = 0.25,
           label = "2017-2022 Benchmark", color = benchmark_color, 
           size = 5, fontface = "bold") +
  # Add time point labels
  annotate("text", x = 365, y = 0.05, label = "1 Year", size = 3, angle = 90) +
  annotate("text", x = 450, y = 0.05, label = "450 Days", size = 3, angle = 90)

print(p1)

# PLOT 2: Difference plot
# Calculate differences at regular intervals
diff_data <- data.frame(
  days = seq(30, min(plot_limit, max_followup), by = 30)
)

for(i in 1:nrow(diff_data)) {
  day <- diff_data$days[i]
  
  # Get your center's survival at this day
  your_idx <- which.min(abs(km_your_center$time - day))
  your_surv <- km_your_center$surv[your_idx]
  
  # Interpolate benchmark survival
  bench_idx_lower <- max(which(benchmark_data$days <= day))
  bench_idx_upper <- min(which(benchmark_data$days >= day))
  
  if(bench_idx_lower == bench_idx_upper) {
    bench_surv <- benchmark_data$survival[bench_idx_lower]
  } else {
    x1 <- benchmark_data$days[bench_idx_lower]
    x2 <- benchmark_data$days[bench_idx_upper]
    y1 <- benchmark_data$survival[bench_idx_lower]
    y2 <- benchmark_data$survival[bench_idx_upper]
    bench_surv <- y1 + (y2 - y1) * (day - x1) / (x2 - x1)
  }
  
  diff_data$difference[i] <- (your_surv - bench_surv) * 100
}

p2 <- ggplot(diff_data, aes(x = days, y = difference)) +
  geom_hline(yintercept = 0, linetype = "solid", color = "gray50") +
  geom_line(size = 1.5, color = "darkblue") +
  geom_point(size = 3, color = "darkblue") +
  geom_area(aes(y = ifelse(difference > 0, difference, 0)), 
            fill = "green", alpha = 0.3) +
  geom_area(aes(y = ifelse(difference < 0, difference, 0)), 
            fill = "red", alpha = 0.3) +
  scale_y_continuous(limits = c(-40, 40), breaks = seq(-40, 40, by = 10)) +
  scale_x_continuous(limits = c(0, plot_limit),
                     breaks = seq(0, plot_limit, by = ifelse(plot_limit > 500, 90, 60))) +
  labs(title = "Survival Difference: Your Center minus Benchmark",
       subtitle = "Positive values indicate better performance",
       x = "Days from Transplant",
       y = "Difference in Survival (%)") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    panel.grid.minor = element_blank()
  ) +
  # Add reference lines
  geom_vline(xintercept = 365, linetype = "dashed", alpha = 0.3) +
  annotate("text", x = 365, y = -35, label = "1 Year", size = 3)

print(p2)

# PLOT 3: Bar chart at key time points
bar_data <- comparison_table %>%
  filter(!is.na(Your_Center_Surv) & !is.na(Benchmark_Surv)) %>%
  select(Time, Your_Center_Surv, Benchmark_Surv) %>%
  pivot_longer(cols = c(Your_Center_Surv, Benchmark_Surv),
               names_to = "Group",
               values_to = "Survival") %>%
  mutate(Group = ifelse(Group == "Your_Center_Surv", 
                        "Your Center", "2017-2022 Benchmark"))

p3 <- ggplot(bar_data, aes(x = Time, y = Survival, fill = Group)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = paste0(round(Survival, 1), "%")), 
            position = position_dodge(width = 0.8),
            vjust = -0.5, size = 3) +
  scale_fill_manual(values = c("Your Center" = your_center_color,
                               "2017-2022 Benchmark" = benchmark_color)) +
  scale_y_continuous(limits = c(0, 110), breaks = seq(0, 100, by = 20)) +
  labs(title = "Survival Rates at Key Time Points",
       y = "Survival Rate (%)",
       x = "") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom",
    legend.title = element_blank()
  )

print(p3)

################################################################################
# PART 6: PERFORMANCE METRICS
################################################################################

cat("\n\nPERFORMANCE METRICS:\n")
cat("====================\n")

# Calculate average performance ratio
perf_ratios <- comparison_table %>%
  filter(!is.na(Your_Center_Surv) & !is.na(Benchmark_Surv)) %>%
  mutate(ratio = Your_Center_Surv / Benchmark_Surv)

avg_ratio <- mean(perf_ratios$ratio, na.rm = TRUE)

cat("\nAverage Performance Ratio: ", sprintf("%.2f", avg_ratio), "\n", sep = "")
if(avg_ratio > 1.1) {
  cat("Interpretation: Your center performs >10% better than benchmark on average\n")
} else if(avg_ratio < 0.9) {
  cat("Interpretation: Your center performs >10% worse than benchmark on average\n")
} else {
  cat("Interpretation: Your center performs similarly to benchmark\n")
}

# Calculate area between curves (if positive = better performance)
# This is a rough approximation
area_difference <- sum(diff_data$difference * 30) / 365.25  # Convert to year-equivalents

cat("\nArea between curves (year-equivalents): ", sprintf("%.1f", area_difference), "\n", sep = "")
if(area_difference > 0) {
  cat("Interpretation: Overall better survival trajectory than benchmark\n")
} else {
  cat("Interpretation: Overall worse survival trajectory than benchmark\n")
}

################################################################################
# PART 7: SUMMARY AND RECOMMENDATIONS
################################################################################

cat("\n\n================================================================================\n")
cat("EXECUTIVE SUMMARY\n")
cat("================================================================================\n")

# Count how many time points show better/worse/similar performance
better <- sum(perf_ratios$ratio > 1.05, na.rm = TRUE)
similar <- sum(perf_ratios$ratio >= 0.95 & perf_ratios$ratio <= 1.05, na.rm = TRUE)
worse <- sum(perf_ratios$ratio < 0.95, na.rm = TRUE)

cat("\nPERFORMANCE OVERVIEW:\n")
cat("- Time points with BETTER performance (>5% above benchmark): ", better, "\n")
cat("- Time points with SIMILAR performance (within 5% of benchmark): ", similar, "\n")
cat("- Time points with WORSE performance (>5% below benchmark): ", worse, "\n")

cat("\nKEY OBSERVATIONS:\n")

# Special case: if no deaths at all
if(sum(bmt_clean$Status == 1) == 0) {
  cat("- EXCEPTIONAL: Your center has had ZERO deaths in the entire follow-up period\n")
  cat("- This represents perfect survival compared to benchmark mortality\n")
  cat("- Consider factors: patient selection, sample size, follow-up duration\n")
}

# Check 1-year performance specifically
year1_your <- comparison_table$Your_Center_Surv[comparison_table$Days == 365]
year1_bench <- comparison_table$Benchmark_Surv[comparison_table$Days == 365]

if(!is.na(year1_your) & !is.na(year1_bench)) {
  cat("\n1-YEAR SURVIVAL SPOTLIGHT:\n")
  cat("- Your Center: ", year1_your, "%\n", sep = "")
  cat("- Benchmark: ", year1_bench, "%\n", sep = "")
  cat("- Difference: ", sprintf("%+.1f", year1_your - year1_bench), " percentage points\n", sep = "")
}

cat("\nRECOMMENDATIONS:\n")
if(nrow(bmt_clean) < 50) {
  cat("1. Small sample size (n<50) - interpret with caution\n")
  cat("2. Continue monitoring as more patients are treated\n")
  cat("3. Consider pooling multiple years for more robust comparisons\n")
}

if(median_followup < 365) {
  cat("- Median follow-up <1 year - need longer follow-up for reliable comparisons\n")
}

if(avg_ratio > 1.1) {
  cat("- Excellent performance - identify and maintain success factors\n")
  cat("- Consider publishing your outcomes and protocols\n")
} else if(avg_ratio < 0.9) {
  cat("- Performance gap identified - review protocols and patient selection\n")
  cat("- Consider quality improvement initiatives\n")
}

cat("\n================================================================================\n")
cat("END OF ANALYSIS\n")
cat("================================================================================\n")

