# test_years_correlation.R
library(DBI)
library(RSQLite)
library(dplyr)

con <- dbConnect(SQLite(), "property_analysis.db")

broadband_dist <- dbGetQuery(con, "
  SELECT p.DistrictName, AVG(b.AvgDownload) as avg_download_speed
  FROM Broadband b
  JOIN Postcode p ON b.Postcode = p.Postcode
  GROUP BY p.DistrictName
")

school_dist <- dbGetQuery(con, "
  SELECT p.DistrictName, AVG(s.Attainment8) as attainment8
  FROM School s
  JOIN Postcode p ON s.Postcode = p.Postcode
  GROUP BY p.DistrictName
")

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

# Test different years of house price data
for (yr in c("2021", "2022", "2023", "2024", "2025")) {
  house_dist <- dbGetQuery(con, paste0("
    SELECT DistrictName, AVG(Price) as avg_price
    FROM HouseTransaction h
    JOIN Postcode p ON h.Postcode = p.Postcode
    WHERE substr(Transfer_Date, 1, 4) = '", yr, "'
    GROUP BY DistrictName
  "))
  
  df_dist <- house_dist %>%
    inner_join(broadband_dist, by = "DistrictName") %>%
    inner_join(school_dist, by = "DistrictName") %>%
    inner_join(district_crime_rate, by = "DistrictName")
  
  cat("\n--- Year:", yr, "---\n")
  t1 <- cor.test(df_dist$avg_price, df_dist$avg_download_speed)
  t2 <- cor.test(df_dist$avg_price, df_dist$drug_rate)
  t3 <- cor.test(df_dist$attainment8, df_dist$avg_price)
  
  cat("House Price vs Download Speed: R =", round(t1$estimate, 3), "p =", round(t1$p.value, 6), "\n")
  cat("House Price vs Drug Rate: R =", round(t2$estimate, 3), "p =", round(t2$p.value, 6), "\n")
  cat("Attainment 8 vs House Price: R =", round(t3$estimate, 3), "p =", round(t3$p.value, 6), "\n")
}

dbDisconnect(con)
