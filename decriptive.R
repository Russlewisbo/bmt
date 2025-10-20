################################################################################
# COMPREHENSIVE DESCRIPTIVE ANALYSIS OF BMT DATASET
# Baseline Clinical Characteristics and Infections
################################################################################

# Load required libraries
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(gtsummary)
library(flextable)
library(lubridate)
library(gridExtra)
library(knitr)
library(kableExtra)

# Set theme for all plots
theme_set(theme_minimal(base_size = 12))

################################################################################
# PART 1: DATA IMPORT AND INITIAL EXPLORATION
################################################################################

cat("================================================================================\n")
cat("BMT DATASET - COMPREHENSIVE DESCRIPTIVE ANALYSIS\n")
cat("================================================================================\n\n")

# Read the data
bmt_data <- read_excel("martabmt.xlsx")

# Basic data overview
cat("DATASET OVERVIEW\n")
cat("================\n")
cat("Total patients:", nrow(bmt_data), "\n")
cat("Total variables:", ncol(bmt_data), "\n")
cat("Data collection period: Examining...\n\n")

# Display column names and types
cat("AVAILABLE VARIABLES:\n")
cat("====================\n")
data_structure <- data.frame(
  Variable = names(bmt_data),
  Type = sapply(bmt_data, function(x) paste(class(x), collapse = "/")),
  Missing = sapply(bmt_data, function(x) sum(is.na(x))),
  Missing_Percent = round(sapply(bmt_data, function(x) sum(is.na(x))/length(x)*100), 1),
  stringsAsFactors = FALSE
)
print(data_structure)

################################################################################
# PART 2: DATA PREPROCESSING
################################################################################

cat("\n\nDATA PREPROCESSING\n")
cat("==================\n")

# Identify and process date columns
date_cols <- names(bmt_data)[sapply(bmt_data, function(x) 
  inherits(x, "Date") || inherits(x, "POSIXct") || inherits(x, "POSIXlt"))]

if(length(date_cols) > 0) {
  cat("Date columns found:", paste(date_cols, collapse = ", "), "\n")
  
  # Convert all date columns to Date class
  for(col in date_cols) {
    bmt_data[[col]] <- as.Date(bmt_data[[col]])
  }
}

# Identify numeric and categorical variables
numeric_vars <- names(bmt_data)[sapply(bmt_data, is.numeric)]
categorical_vars <- names(bmt_data)[!sapply(bmt_data, is.numeric) & 
                                      !names(bmt_data) %in% date_cols]

cat("Numeric variables:", length(numeric_vars), "\n")
cat("Categorical variables:", length(categorical_vars), "\n")
cat("Date variables:", length(date_cols), "\n\n")

################################################################################
# PART 3: PATIENT DEMOGRAPHICS AND BASELINE CHARACTERISTICS
################################################################################

cat("PATIENT DEMOGRAPHICS AND BASELINE CHARACTERISTICS\n")
cat("==================================================\n\n")

# Create a clean dataset for analysis
# Look for common demographic variables
demographic_vars <- c()
clinical_vars <- c()
infection_vars <- c()

# Search for age-related variables
age_candidates <- grep("age|eta|Age|ETA", names(bmt_data), ignore.case = TRUE, value = TRUE)
if(length(age_candidates) > 0) {
  demographic_vars <- c(demographic_vars, age_candidates[1])
  cat("Age variable found:", age_candidates[1], "\n")
}

# Search for sex/gender variables
sex_candidates <- grep("sex|gender|sesso|Sex", names(bmt_data), ignore.case = TRUE, value = TRUE)
if(length(sex_candidates) > 0) {
  demographic_vars <- c(demographic_vars, sex_candidates[1])
  cat("Sex variable found:", sex_candidates[1], "\n")
}

# Search for diagnosis variables
diagnosis_candidates <- grep("diagnos|disease|malatt|patolog", names(bmt_data), 
                             ignore.case = TRUE, value = TRUE)
if(length(diagnosis_candidates) > 0) {
  clinical_vars <- c(clinical_vars, diagnosis_candidates)
  cat("Diagnosis variables found:", paste(diagnosis_candidates, collapse = ", "), "\n")
}

# Search for transplant-related variables
transplant_candidates <- grep("transplant|trapianto|donor|donat|HLA|stem", 
                              names(bmt_data), ignore.case = TRUE, value = TRUE)
if(length(transplant_candidates) > 0) {
  clinical_vars <- c(clinical_vars, transplant_candidates)
  cat("Transplant variables found:", length(transplant_candidates), "\n")
}

# Search for infection-related variables
infection_candidates <- grep("infect|infez|virus|batter|fung|CMV|EBV|bacterial|viral", 
                             names(bmt_data), ignore.case = TRUE, value = TRUE)
if(length(infection_candidates) > 0) {
  infection_vars <- infection_candidates
  cat("Infection variables found:", length(infection_candidates), "\n")
}

cat("\n")

################################################################################
# PART 4: SUMMARY STATISTICS FOR CONTINUOUS VARIABLES
################################################################################

cat("\nCONTINUOUS VARIABLES - SUMMARY STATISTICS\n")
cat("==========================================\n\n")

if(length(numeric_vars) > 0) {
  # Create summary statistics table for numeric variables
  numeric_summary <- data.frame(
    Variable = character(),
    N = integer(),
    Missing = integer(),
    Mean = numeric(),
    SD = numeric(),
    Median = numeric(),
    Q1 = numeric(),
    Q3 = numeric(),
    Min = numeric(),
    Max = numeric(),
    stringsAsFactors = FALSE
  )
  
  for(var in numeric_vars) {
    if(sum(!is.na(bmt_data[[var]])) > 0) {
      numeric_summary <- rbind(numeric_summary, data.frame(
        Variable = var,
        N = sum(!is.na(bmt_data[[var]])),
        Missing = sum(is.na(bmt_data[[var]])),
        Mean = round(mean(bmt_data[[var]], na.rm = TRUE), 2),
        SD = round(sd(bmt_data[[var]], na.rm = TRUE), 2),
        Median = round(median(bmt_data[[var]], na.rm = TRUE), 2),
        Q1 = round(quantile(bmt_data[[var]], 0.25, na.rm = TRUE), 2),
        Q3 = round(quantile(bmt_data[[var]], 0.75, na.rm = TRUE), 2),
        Min = round(min(bmt_data[[var]], na.rm = TRUE), 2),
        Max = round(max(bmt_data[[var]], na.rm = TRUE), 2),
        stringsAsFactors = FALSE
      ))
    }
  }
  
  # Display first 10 numeric variables
  if(nrow(numeric_summary) > 0) {
    print(head(numeric_summary, 10))
    
    # Save full table
    write.csv(numeric_summary, "numeric_summary_statistics.csv", row.names = FALSE)
    cat("\nFull numeric summary saved to 'numeric_summary_statistics.csv'\n")
  }
}

################################################################################
# PART 5: CATEGORICAL VARIABLES - FREQUENCY TABLES
################################################################################

cat("\n\nCATEGORICAL VARIABLES - FREQUENCY TABLES\n")
cat("=========================================\n\n")

if(length(categorical_vars) > 0) {
  # Process first 5 categorical variables as examples
  for(i in 1:min(5, length(categorical_vars))) {
    var <- categorical_vars[i]
    cat("\nVariable:", var, "\n")
    cat(rep("-", nchar(var) + 10), sep = "", "\n")
    
    freq_table <- table(bmt_data[[var]], useNA = "ifany")
    prop_table <- prop.table(freq_table) * 100
    
    summary_table <- data.frame(
      Category = names(freq_table),
      Frequency = as.vector(freq_table),
      Percentage = round(as.vector(prop_table), 1)
    )
    
    print(summary_table)
  }
  
  if(length(categorical_vars) > 5) {
    cat("\n... and", length(categorical_vars) - 5, "more categorical variables\n")
  }
}

################################################################################
# PART 6: INFECTION ANALYSIS
################################################################################

cat("\n\nINFECTION ANALYSIS\n")
cat("==================\n\n")

if(length(infection_vars) > 0) {
  cat("Infection-related variables found:\n")
  for(var in infection_vars) {
    cat("-", var, "\n")
  }
  
  # Analyze each infection variable
  infection_summary <- list()
  
  for(var in infection_vars) {
    cat("\n", var, ":\n", sep = "")
    
    if(is.numeric(bmt_data[[var]])) {
      # Numeric infection variable (e.g., counts, days)
      summary_stats <- c(
        N = sum(!is.na(bmt_data[[var]])),
        Mean = mean(bmt_data[[var]], na.rm = TRUE),
        SD = sd(bmt_data[[var]], na.rm = TRUE),
        Median = median(bmt_data[[var]], na.rm = TRUE),
        Min = min(bmt_data[[var]], na.rm = TRUE),
        Max = max(bmt_data[[var]], na.rm = TRUE)
      )
      print(round(summary_stats, 2))
      
    } else {
      # Categorical infection variable (e.g., yes/no, type)
      freq_table <- table(bmt_data[[var]], useNA = "ifany")
      prop_table <- round(prop.table(freq_table) * 100, 1)
      
      for(j in 1:length(freq_table)) {
        cat("  ", names(freq_table)[j], ": ", 
            freq_table[j], " (", prop_table[j], "%)\n", sep = "")
      }
    }
    
    infection_summary[[var]] <- bmt_data[[var]]
  }
  
  # Calculate overall infection rate if possible
  # Look for any binary infection indicator
  binary_infection_vars <- infection_vars[sapply(infection_vars, function(x) {
    unique_vals <- unique(bmt_data[[x]][!is.na(bmt_data[[x]])])
    length(unique_vals) <= 3 && !is.numeric(bmt_data[[x]])
  })]
  
  if(length(binary_infection_vars) > 0) {
    cat("\n\nOVERALL INFECTION RATES:\n")
    cat("========================\n")
    for(var in binary_infection_vars) {
      infection_rate <- sum(bmt_data[[var]] %in% c("Yes", "yes", "SI", "Si", "1", 1, TRUE), na.rm = TRUE)
      total_valid <- sum(!is.na(bmt_data[[var]]))
      cat(var, ": ", infection_rate, "/", total_valid, 
          " (", round(infection_rate/total_valid*100, 1), "%)\n", sep = "")
    }
  }
} else {
  cat("No specific infection variables identified in the dataset.\n")
  cat("Please check column names or specify infection variables manually.\n")
}

################################################################################
# PART 7: CREATE PUBLICATION-READY TABLE 1
################################################################################

cat("\n\nCREATING PUBLICATION-READY TABLE 1\n")
cat("====================================\n\n")

# Select variables for Table 1
# This will include key demographics and clinical characteristics
table1_vars <- unique(c(demographic_vars, 
                        head(clinical_vars, 5),  # First 5 clinical variables
                        head(infection_vars, 3))) # First 3 infection variables

if(length(table1_vars) > 0) {
  # Remove any duplicates and NAs
  table1_vars <- unique(table1_vars[!is.na(table1_vars)])
  
  # Only keep variables that actually exist in the dataset
  table1_vars <- table1_vars[table1_vars %in% names(bmt_data)]
  
  if(length(table1_vars) > 0) {
    # Create the table using gtsummary
    table1 <- bmt_data %>%
      select(all_of(table1_vars)) %>%
      tbl_summary(
        missing = "ifany",
        statistic = list(
          all_continuous() ~ "{mean} ({sd})",
          all_categorical() ~ "{n} ({p}%)"
        )
      ) %>%
      modify_header(label ~ "**Characteristic**") %>%
      modify_caption("**Table 1. Patient Characteristics**") %>%
      bold_labels()
    
    # Display the table
    print(table1)
    
    # Save as HTML
    table1 %>%
      as_flex_table() %>%
      save_as_html(path = "Table1_Patient_Characteristics.html")
    
    cat("\nTable 1 saved as 'Table1_Patient_Characteristics.html'\n")
  } else {
    cat("\nNo valid variables found for Table 1. Please check variable names.\n")
  }
} else {
  cat("\nNo variables selected for Table 1.\n")
}

################################################################################
# PART 8: VISUALIZATIONS
################################################################################

cat("\n\nGENERATING VISUALIZATIONS\n")
cat("==========================\n\n")

# List to store plots
plots <- list()

# 1. Age distribution (if available)
if(length(age_candidates) > 0 && age_candidates[1] %in% names(bmt_data)) {
  age_var <- age_candidates[1]
  if(is.numeric(bmt_data[[age_var]])) {
    p1 <- ggplot(bmt_data, aes(x = .data[[age_var]])) +
      geom_histogram(bins = 20, fill = "steelblue", color = "white", alpha = 0.8) +
      geom_vline(aes(xintercept = mean(bmt_data[[age_var]], na.rm = TRUE)),
                 color = "red", linetype = "dashed", size = 1) +
      labs(title = "Age Distribution",
           x = "Age (years)",
           y = "Number of Patients") +
      theme_minimal(base_size = 12)
    
    plots$age <- p1
    print(p1)
    ggsave("age_distribution.png", p1, width = 8, height = 6, dpi = 300)
  }
}

# 2. Sex distribution (if available)
if(length(sex_candidates) > 0 && sex_candidates[1] %in% names(bmt_data)) {
  sex_var <- sex_candidates[1]
  sex_summary <- table(bmt_data[[sex_var]])
  
  if(length(sex_summary) <= 5) {  # Only plot if reasonable number of categories
    sex_df <- data.frame(
      Category = names(sex_summary),
      Count = as.vector(sex_summary)
    )
    
    p2 <- ggplot(sex_df, aes(x = Category, y = Count, fill = Category)) +
      geom_bar(stat = "identity", alpha = 0.8) +
      geom_text(aes(label = Count), vjust = -0.5, size = 4) +
      labs(title = "Sex Distribution",
           x = "",
           y = "Number of Patients") +
      theme_minimal(base_size = 12) +
      theme(legend.position = "none")
    
    plots$sex <- p2
    print(p2)
    ggsave("sex_distribution.png", p2, width = 8, height = 6, dpi = 300)
  }
}

# 3. Timeline plot if transplant dates are available
transplant_date_cols <- grep("data.*trapianto|transplant.*date", names(bmt_data), 
                             ignore.case = TRUE, value = TRUE)
if(length(transplant_date_cols) > 0) {
  date_col <- transplant_date_cols[1]
  if(inherits(bmt_data[[date_col]], "Date") || 
     !all(is.na(as.Date(bmt_data[[date_col]], origin = "1899-12-30")))) {
    
    # Convert to date if needed
    if(!inherits(bmt_data[[date_col]], "Date")) {
      bmt_data[[date_col]] <- as.Date(bmt_data[[date_col]], origin = "1899-12-30")
    }
    
    # Create timeline
    timeline_data <- bmt_data %>%
      filter(!is.na(.data[[date_col]])) %>%
      mutate(Year = year(.data[[date_col]]),
             Month = floor_date(.data[[date_col]], "month"))
    
    p3 <- ggplot(timeline_data, aes(x = Month)) +
      geom_histogram(bins = 30, fill = "darkgreen", alpha = 0.7, color = "white") +
      labs(title = "Transplant Timeline",
           x = "Date",
           y = "Number of Transplants") +
      scale_x_date(date_breaks = "6 months", date_labels = "%b %Y") +
      theme_minimal(base_size = 12) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    plots$timeline <- p3
    print(p3)
    ggsave("transplant_timeline.png", p3, width = 10, height = 6, dpi = 300)
  }
}

# 4. Infection rates visualization (if available)
if(length(binary_infection_vars) > 0) {
  infection_rates <- data.frame(
    Infection_Type = character(),
    Rate = numeric(),
    stringsAsFactors = FALSE
  )
  
  for(var in head(binary_infection_vars, 5)) {  # Top 5 infection variables
    rate <- sum(bmt_data[[var]] %in% c("Yes", "yes", "SI", "Si", "1", 1, TRUE), na.rm = TRUE)
    total <- sum(!is.na(bmt_data[[var]]))
    if(total > 0) {
      infection_rates <- rbind(infection_rates, data.frame(
        Infection_Type = var,
        Rate = rate/total * 100,
        stringsAsFactors = FALSE
      ))
    }
  }
  
  if(nrow(infection_rates) > 0) {
    p4 <- ggplot(infection_rates, aes(x = reorder(Infection_Type, Rate), y = Rate)) +
      geom_bar(stat = "identity", fill = "coral", alpha = 0.8) +
      geom_text(aes(label = paste0(round(Rate, 1), "%")), hjust = -0.2, size = 4) +
      coord_flip() +
      labs(title = "Infection Rates",
           x = "",
           y = "Percentage (%)") +
      theme_minimal(base_size = 12) +
      expand_limits(y = max(infection_rates$Rate) * 1.1)
    
    plots$infections <- p4
    print(p4)
    ggsave("infection_rates.png", p4, width = 10, height = 6, dpi = 300)
  }
}

cat("\nVisualizations saved as PNG files\n")

################################################################################
# PART 9: MISSING DATA ANALYSIS
################################################################################

cat("\n\nMISSING DATA ANALYSIS\n")
cat("=====================\n\n")

# Calculate missing data percentages
missing_summary <- data.frame(
  Variable = names(bmt_data),
  Missing_Count = sapply(bmt_data, function(x) sum(is.na(x))),
  Missing_Percent = round(sapply(bmt_data, function(x) sum(is.na(x))/length(x)*100), 1)
) %>%
  arrange(desc(Missing_Percent))

# Display variables with >5% missing
high_missing <- missing_summary[missing_summary$Missing_Percent > 5, ]

if(nrow(high_missing) > 0) {
  cat("Variables with >5% missing data:\n")
  print(high_missing)
  
  # Create missing data visualization
  if(nrow(high_missing) <= 20) {  # Only plot if reasonable number
    p5 <- ggplot(high_missing, aes(x = reorder(Variable, Missing_Percent), 
                                   y = Missing_Percent)) +
      geom_bar(stat = "identity", fill = "darkred", alpha = 0.7) +
      geom_text(aes(label = paste0(Missing_Percent, "%")), 
                hjust = -0.2, size = 3) +
      coord_flip() +
      labs(title = "Variables with Missing Data (>5%)",
           x = "",
           y = "Missing (%)") +
      theme_minimal(base_size = 10) +
      expand_limits(y = max(high_missing$Missing_Percent) * 1.1)
    
    print(p5)
    ggsave("missing_data_analysis.png", p5, width = 10, height = 8, dpi = 300)
  }
} else {
  cat("No variables have >5% missing data - excellent data completeness!\n")
}

################################################################################
# PART 10: FINAL SUMMARY REPORT
################################################################################

cat("\n\n================================================================================\n")
cat("ANALYSIS SUMMARY REPORT\n")
cat("================================================================================\n\n")

cat("1. DATASET OVERVIEW:\n")
cat("   - Total patients analyzed:", nrow(bmt_data), "\n")
cat("   - Total variables:", ncol(bmt_data), "\n")
cat("   - Numeric variables:", length(numeric_vars), "\n")
cat("   - Categorical variables:", length(categorical_vars), "\n")
cat("   - Date variables:", length(date_cols), "\n\n")

cat("2. KEY FINDINGS:\n")

# Age summary (if available)
if(length(age_candidates) > 0 && age_candidates[1] %in% names(bmt_data)) {
  age_var <- age_candidates[1]
  if(is.numeric(bmt_data[[age_var]])) {
    cat("   - Median age:", median(bmt_data[[age_var]], na.rm = TRUE), "years\n")
    cat("   - Age range:", min(bmt_data[[age_var]], na.rm = TRUE), "-", 
        max(bmt_data[[age_var]], na.rm = TRUE), "years\n")
  }
}

# Sex distribution (if available)
if(length(sex_candidates) > 0) {
  sex_var <- sex_candidates[1]
  sex_table <- table(bmt_data[[sex_var]])
  cat("   - Sex distribution:\n")
  for(i in 1:length(sex_table)) {
    cat("     •", names(sex_table)[i], ":", sex_table[i], 
        "(", round(sex_table[i]/sum(sex_table)*100, 1), "%)\n")
  }
}

# Overall infection rate (if available)
if(length(binary_infection_vars) > 0) {
  cat("\n3. INFECTION SUMMARY:\n")
  for(var in head(binary_infection_vars, 3)) {
    rate <- sum(bmt_data[[var]] %in% c("Yes", "yes", "SI", "Si", "1", 1, TRUE), na.rm = TRUE)
    total <- sum(!is.na(bmt_data[[var]]))
    if(total > 0) {
      cat("   -", var, ":", rate, "/", total, 
          "(", round(rate/total*100, 1), "%)\n")
    }
  }
}

cat("\n4. DATA QUALITY:\n")
overall_missing <- mean(sapply(bmt_data, function(x) sum(is.na(x))/length(x)*100))
cat("   - Overall missing data:", round(overall_missing, 1), "%\n")
cat("   - Variables with >20% missing:", 
    sum(missing_summary$Missing_Percent > 20), "\n")

cat("\n5. OUTPUT FILES GENERATED:\n")
cat("   - numeric_summary_statistics.csv\n")
cat("   - Table1_Patient_Characteristics.html\n")
cat("   - age_distribution.png\n")
cat("   - sex_distribution.png\n")
cat("   - transplant_timeline.png\n")
cat("   - infection_rates.png\n")
cat("   - missing_data_analysis.png\n")

cat("\n================================================================================\n")
cat("ANALYSIS COMPLETED SUCCESSFULLY\n")
cat("================================================================================\n")

