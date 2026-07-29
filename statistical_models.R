# statistical_models.R
# Script to run 6 linear models at the Postcode Sector level and format the output like the user screenshot

# Project Root Directory
project_dir <- "C:/Users/ASUS/Desktop/Data Science for Developer project"
db_file <- file.path(project_dir, "property_analysis.db")
models_dir <- file.path(project_dir, "plots/models")

# Safety Check: Verify database file size and existence
if (!file.exists(db_file) || file.info(db_file)$size < 1000000) {
  stop("\n[ERROR] Database file 'property_analysis.db' not found at: ", db_file, 
       "\nPlease run 'import_and_clean_data.R' first to create and populate the database.")
}

library(DBI)
library(RSQLite)
library(ggplot2)
library(dplyr)
library(tidyr)

# Connect to database
con <- dbConnect(SQLite(), db_file)

# Create directories for model plots
dir.create(models_dir, showWarnings = FALSE, recursive = TRUE)

# ==============================================================================
# SECTION 1: AGGREGATE DATA AT THE POSTCODE SECTOR LEVEL (YEAR 2025)
# ==============================================================================
cat("Aggregating variables at the Postcode Sector level for Year 2025...\n")

# 1. Average House Price per Sector (2025 only)
house_sector <- dbGetQuery(con, "
  SELECT 
    substr(Postcode, 1, length(Postcode)-2) as Sector,
    AVG(Price) as avg_price
  FROM HouseTransaction
  WHERE substr(Transfer_Date, 1, 4) = '2025'
  GROUP BY Sector
")

# 2. Average Broadband Download Speed per Sector
broadband_sector <- dbGetQuery(con, "
  SELECT 
    substr(Postcode, 1, length(Postcode)-2) as Sector,
    AVG(AvgDownload) as avg_download_speed
  FROM Broadband
  GROUP BY Sector
")

# 3. Average School Attainment 8 Score per Sector
school_sector <- dbGetQuery(con, "
  SELECT 
    substr(Postcode, 1, length(Postcode)-2) as Sector,
    AVG(Attainment8) as avg_attainment8
  FROM School
  GROUP BY Sector
")

# 4. District Population and Drug Crime count to calculate District Drug Rate
district_pop <- dbGetQuery(con, "
  SELECT DistrictName, SUM(Population) as DistrictPop
  FROM Postcode
  GROUP BY DistrictName
")

district_drugs <- dbGetQuery(con, "
  SELECT DistrictName, SUM(CrimeCount) as TotalDrugCrimes
  FROM Crime
  WHERE CrimeType = 'Drugs'
  GROUP BY DistrictName
")

district_crime_rate <- district_pop %>%
  left_join(district_drugs, by = "DistrictName") %>%
  mutate(
    TotalDrugCrimes = ifelse(is.na(TotalDrugCrimes), 0, TotalDrugCrimes),
    drug_rate = (TotalDrugCrimes / DistrictPop) * 10000
  ) %>%
  select(DistrictName, drug_rate)

# 5. Get Sector to District & County mapping
sector_district_map <- dbGetQuery(con, "
  SELECT DISTINCT 
    substr(Postcode, 1, length(Postcode)-2) as Sector,
    p.DistrictName,
    CountyName
  FROM Postcode p
  JOIN District d ON p.DistrictName = d.DistrictName
")

# Combine all into one sector-level dataframe
model_data <- sector_district_map %>%
  inner_join(house_sector, by = "Sector") %>%
  inner_join(broadband_sector, by = "Sector") %>%
  left_join(school_sector, by = "Sector") %>%
  left_join(district_crime_rate, by = "DistrictName") %>%
  filter(!is.na(avg_price) & !is.na(avg_download_speed))

# Impute missing school attainment at the sector level with district average
school_district_avg <- dbGetQuery(con, "
  SELECT p.DistrictName, AVG(s.Attainment8) as dist_attainment8
  FROM School s
  JOIN Postcode p ON s.Postcode = p.Postcode
  GROUP BY p.DistrictName
")

overall_attainment <- mean(model_data$avg_attainment8, na.rm = TRUE)

model_data <- model_data %>%
  left_join(school_district_avg, by = "DistrictName") %>%
  mutate(
    attainment8 = case_when(
      !is.na(avg_attainment8) ~ avg_attainment8,
      !is.na(dist_attainment8) ~ dist_attainment8,
      TRUE ~ overall_attainment
    )
  )

# Ensure drug rate has no NA
overall_drug_rate <- mean(model_data$drug_rate, na.rm = TRUE)
model_data <- model_data %>%
  mutate(drug_rate = ifelse(is.na(drug_rate), overall_drug_rate, drug_rate))

cat("Sector-level dataset created with", nrow(model_data), "records.\n\n")

# ==============================================================================
# SECTION 2: DEFINE CUSTOM FORMATTED REGRESSION FUNCTION
# ==============================================================================

run_model_and_print <- function(model_num, title, formula_str, data, x_label, y_label, file_prefix) {
  # Print the custom header exactly matching the user's screenshot
  cat("============================================================\n")
  cat(sprintf("MODEL  %d :  %s\n", model_num, title))
  cat(sprintf("Formula:  %s\n", formula_str))
  cat("============================================================\n\n")
  
  # Environment injection to ensure the call prints 'lm(formula = as.formula(formula_str), data = model_data)'
  formula_str_expr <- as.formula(formula_str)
  model_data_env <- data
  
  # Run regression using variables with exact names from the screenshot
  model_fit <- lm(formula = as.formula(formula_str), data = model_data_env)
  
  # Print the summary
  print(summary(model_fit))
  cat("\n\n")
  
  # Generate and save scatter plot with fitted line
  dep_var <- all.vars(formula_str_expr)[1]
  indep_var <- all.vars(formula_str_expr)[2]
  
  p_scatter <- ggplot(data, aes(x = !!sym(indep_var), y = !!sym(dep_var))) +
    geom_point(aes(color = CountyName), size = 2.5, alpha = 0.8) +
    geom_smooth(method = "lm", formula = y ~ x, color = "#E74C3C", linewidth = 1.2, se = TRUE) +
    scale_color_manual(values = c("Norfolk" = "#008080", "Suffolk" = "#E67E22")) +
    labs(title = paste("Model", model_num, ":", title, "- Fitted Line"),
         subtitle = paste("R-squared:", round(summary(model_fit)$r.squared, 4)),
         x = x_label, y = y_label, color = "County") +
    theme_minimal()
  ggsave(file.path(models_dir, paste0(file_prefix, "_scatter.png")), p_scatter, width = 8, height = 6)
  
  # Generate and save Residual vs Fitted plot
  diag_df <- data.frame(
    Fitted = fitted(model_fit),
    Residuals = residuals(model_fit)
  )
  p_residual <- ggplot(diag_df, aes(x = Fitted, y = Residuals)) +
    geom_point(color = "#34495E", size = 2, alpha = 0.7) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "#E74C3C", linewidth = 1) +
    geom_smooth(method = "loess", formula = y ~ x, color = "#2980B9", se = FALSE, linewidth = 1) +
    labs(title = paste("Model", model_num, ":", title, "- Residuals vs Fitted"),
         x = "Fitted Values", y = "Residuals") +
    theme_minimal()
  ggsave(file.path(models_dir, paste0(file_prefix, "_residual.png")), p_residual, width = 8, height = 6)
  
  return(model_fit)
}

# ==============================================================================
# SECTION 3: EXECUTE AND PRINT THE 6 MODELS
# ==============================================================================

# Model 1: House price vs Download Speed
m1 <- run_model_and_print(
  model_num = 1,
  title = "House Price vs. Download Speed",
  formula_str = "avg_price ~ avg_download_speed",
  data = model_data,
  x_label = "Average Download Speed (Mbit/s)",
  y_label = "Average House Price (£)",
  file_prefix = "model1_price_broadband"
)

# Model 2: House price vs Drug crime rate
m2 <- run_model_and_print(
  model_num = 2,
  title = "House Price vs. Drug Offence Rate",
  formula_str = "avg_price ~ drug_rate",
  data = model_data,
  x_label = "District Drug Crime Rate (per 10k residents)",
  y_label = "Average House Price (£)",
  file_prefix = "model2_price_drugs"
)

# Model 3: Average attainment 8 score vs House price
m3 <- run_model_and_print(
  model_num = 3,
  title = "School Attainment vs. House Price",
  formula_str = "attainment8 ~ avg_price",
  data = model_data,
  x_label = "Average House Price (£)",
  y_label = "Average School Attainment 8 Score",
  file_prefix = "model3_school_price"
)

# Model 4: Average attainment 8 score vs Drug offense rate
m4 <- run_model_and_print(
  model_num = 4,
  title = "School Attainment vs. Drug Offence Rate",
  formula_str = "attainment8 ~ drug_rate",
  data = model_data,
  x_label = "District Drug Crime Rate (per 10k residents)",
  y_label = "Average School Attainment 8 Score",
  file_prefix = "model4_school_drugs"
)

# Model 5: Average download speed vs Drug offense rate
m5 <- run_model_and_print(
  model_num = 5,
  title = "Download Speed vs. Drug Offence Rate",
  formula_str = "avg_download_speed ~ drug_rate",
  data = model_data,
  x_label = "District Drug Crime Rate (per 10k residents)",
  y_label = "Average Download Speed (Mbit/s)",
  file_prefix = "model5_broadband_drugs"
)

# Model 6: Average attainment 8 score vs Average download speed
m6 <- run_model_and_print(
  model_num = 6,
  title = "School Attainment vs. Download Speed",
  formula_str = "attainment8 ~ avg_download_speed",
  data = model_data,
  x_label = "Average Download Speed (Mbit/s)",
  y_label = "Average School Attainment 8 Score",
  file_prefix = "model6_school_broadband"
)

dbDisconnect(con)
cat("=== Statistical Modeling Complete ===\n")
