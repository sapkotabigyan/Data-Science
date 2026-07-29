# recommendation_system.R
# R Script to build a property recommendation system for Norfolk and Suffolk using Absolute Paths

cat("=== Starting Recommendation System ===\n")

# Project Root Directory
project_dir <- "C:/Users/ASUS/Desktop/Data Science for Developer project"
db_file <- file.path(project_dir, "property_analysis.db")

# Safety Check: Verify database file size and existence
if (!file.exists(db_file) || file.info(db_file)$size < 1000000) {
  stop("\n[ERROR] Database file 'property_analysis.db' not found at: ", db_file, 
       "\nPlease run 'import_and_clean_data.R' first to create and populate the database.")
}

library(DBI)
library(RSQLite)
library(dplyr)
library(tidyr)

# Connect to database
con <- dbConnect(SQLite(), db_file)

# 1. Fetch town-level data with counts directly from Postcode and District tables
town_raw <- dbGetQuery(con, "
  SELECT 
    p.TownName,
    p.DistrictName,
    d.CountyName,
    COUNT(h.Transaction_ID) as TransactionCount,
    AVG(h.Price) as AvgPrice
  FROM HouseTransaction h
  JOIN Postcode p ON h.Postcode = p.Postcode
  JOIN District d ON p.DistrictName = d.DistrictName
  GROUP BY p.TownName, p.DistrictName, d.CountyName
")

# Average broadband speeds per town
broadband_town <- dbGetQuery(con, "
  SELECT p.TownName, AVG(b.AvgDownload) as AvgDownloadSpeed
  FROM Broadband b
  JOIN Postcode p ON b.Postcode = p.Postcode
  GROUP BY p.TownName
")

# Average school attainment per town (and district-level for imputation)
school_town <- dbGetQuery(con, "
  SELECT p.TownName, AVG(s.Attainment8) as AvgAttainment8
  FROM School s
  JOIN Postcode p ON s.Postcode = p.Postcode
  GROUP BY p.TownName
")

school_district <- dbGetQuery(con, "
  SELECT p.DistrictName, AVG(s.Attainment8) as DistAttainment8
  FROM School s
  JOIN Postcode p ON s.Postcode = p.Postcode
  GROUP BY p.DistrictName
")

# District Crime rates (for safety metric)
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
    DrugRate = (TotalDrugCrimes / DistrictPop) * 10000
  ) %>%
  select(DistrictName, DrugRate)

# Merge datasets
df_all <- town_raw %>%
  left_join(broadband_town, by = "TownName") %>%
  left_join(school_town, by = "TownName") %>%
  left_join(school_district, by = "DistrictName") %>%
  left_join(district_crime_rate, by = "DistrictName")

# Impute missing town attainment with district average
overall_avg_att8 <- mean(df_all$AvgAttainment8, na.rm = TRUE)
df_all <- df_all %>%
  mutate(
    Attainment8 = case_when(
      !is.na(AvgAttainment8) ~ AvgAttainment8,
      !is.na(DistAttainment8) ~ DistAttainment8,
      TRUE ~ overall_avg_att8
    )
  )

# Impute missing broadband speed with overall mean
overall_avg_speed <- mean(df_all$AvgDownloadSpeed, na.rm = TRUE)
df_all <- df_all %>%
  mutate(AvgDownloadSpeed = ifelse(is.na(AvgDownloadSpeed), overall_avg_speed, AvgDownloadSpeed))

# 2. Filter for Main Towns (at least 150 transactions over 5 years)
min_transactions <- 150
df_main_towns <- df_all %>%
  filter(TransactionCount >= min_transactions)

cat("Filtered down to", nrow(df_main_towns), "main towns out of", nrow(df_all), "total locations.\n")

# 3. Normalize characteristics to 0 - 10 scale
normalize_inverse <- function(x) {
  10 * (max(x, na.rm = TRUE) - x) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
}

normalize_direct <- function(x) {
  10 * (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
}

df_scored <- df_main_towns %>%
  mutate(
    Score_Affordability = normalize_inverse(AvgPrice),
    Score_Connectivity = normalize_direct(AvgDownloadSpeed),
    Score_Safety = normalize_inverse(DrugRate),
    Score_Education = normalize_direct(Attainment8)
  )

# 4. Weighted Scoring System
w_afford <- 0.35
w_connect <- 0.25
w_safety <- 0.20
w_educ <- 0.20

df_scored <- df_scored %>%
  mutate(
    FinalScore = (Score_Affordability * w_afford) +
                 (Score_Connectivity * w_connect) +
                 (Score_Safety * w_safety) +
                 (Score_Education * w_educ)
  )

# 5. Display Top 3 Towns in each County
cat("\n==================================================\n")
cat("TOP 3 PROPERTY INVESTMENT TOWNS IN NORFOLK\n")
cat("==================================================\n")
norfolk_top <- df_scored %>%
  filter(CountyName == "Norfolk") %>%
  arrange(desc(FinalScore)) %>%
  slice(1:3) %>%
  select(TownName, DistrictName, AvgPrice, AvgDownloadSpeed, DrugRate, Attainment8, FinalScore)

print(norfolk_top)

cat("\n==================================================\n")
cat("TOP 3 PROPERTY INVESTMENT TOWNS IN SUFFOLK\n")
cat("==================================================\n")
suffolk_top <- df_scored %>%
  filter(CountyName == "Suffolk") %>%
  arrange(desc(FinalScore)) %>%
  slice(1:3) %>%
  select(TownName, DistrictName, AvgPrice, AvgDownloadSpeed, DrugRate, Attainment8, FinalScore)

print(suffolk_top)

# Save the scores to CSV for reporting
write.csv(df_scored, file.path(project_dir, "plots/town_recommendation_scores.csv"), row.names = FALSE)
cat("\nSaved recommendation scores to 'plots/town_recommendation_scores.csv'.\n")

dbDisconnect(con)
cat("=== Recommendation System Complete ===\n")
