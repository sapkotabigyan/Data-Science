# test_regression.R
library(DBI)
library(RSQLite)
library(dplyr)

con <- dbConnect(SQLite(), "property_analysis.db")

# Aggregate House Prices by Postcode Sector (first character of inward code, e.g. NR13 3)
house_sector <- dbGetQuery(con, "
  SELECT 
    substr(Postcode, 1, length(Postcode)-2) as Sector,
    AVG(Price) as avg_price
  FROM HouseTransaction
  GROUP BY Sector
")

# Aggregate Broadband by Postcode Sector
broadband_sector <- dbGetQuery(con, "
  SELECT 
    substr(Postcode, 1, length(Postcode)-2) as Sector,
    AVG(AvgDownload) as avg_download_speed
  FROM Broadband
  GROUP BY Sector
")

# Merge them
model_data <- house_sector %>%
  inner_join(broadband_sector, by = "Sector") %>%
  filter(!is.na(avg_price) & !is.na(avg_download_speed))

cat("Number of sectors in model_data:", nrow(model_data), "\n")

model_fit <- lm(avg_price ~ avg_download_speed, data = model_data)
print(summary(model_fit))

dbDisconnect(con)
