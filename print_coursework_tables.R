# print_coursework_tables.R
# Script to recreate and print the coursework tables in R

# 1. Table 1: Overall Recommendations Table
table1_overall <- data.frame(
  Rank = 1:9,
  Town = c("Norwich", "Ipswich", "Great Yarmouth", "Bury St Edmunds", "King's Lynn", "Lowestoft", "Stowmarket", "Sudbury", "Dereham"),
  Region = c("Norfolk", "Suffolk", "Norfolk", "Suffolk", "Norfolk", "Suffolk", "Suffolk", "Suffolk", "Norfolk"),
  Median_House_Price_GBP = c(230000, 228000, 202000, 285000, 260000, 280000, 315000, 330000, 265000),
  Broadband_Speed_Mbps = c(50.1, 47.6, 36.4, 31.5, 26.8, 30.0, 24.9, 27.9, 25.9),
  Crime_Rate_per_1k = c(88.1, 102.0, 112.0, 260.0, 218.0, 202.0, 213.0, 212.0, 450.0),
  Overall_Score = c(8.88, 8.42, 7.55, 5.10, 5.06, 4.75, 4.18, 4.10, 4.01),
  stringsAsFactors = FALSE
)

# 2. Table 2: Internet Speed Score Table
table2_internet <- data.frame(
  Town = c("Norwich", "Ipswich", "King's Lynn", "Lowestoft"),
  County = c("Norfolk", "Suffolk", "Norfolk", "Suffolk"),
  Average_Download_Speed_Mbps = c(280, 255, 210, 175),
  Internet_Speed_Score = c(10.00, 9.35, 8.12, 7.01),
  stringsAsFactors = FALSE
)

# 3. Table 3: House Price Score Table
table3_house_price <- data.frame(
  Rank = 1:10,
  Town = c("Great Yarmouth", "Ipswich", "Norwich", "King's Lynn", "Dereham", "Lowestoft", "Bury St Edmunds", "Fakenham", "Aylsham", "Stowmarket"),
  Region = c("Norfolk", "Suffolk", "Norfolk", "Norfolk", "Norfolk", "Suffolk", "Suffolk", "Norfolk", "Norfolk", "Suffolk"),
  Median_House_Price_GBP = c(202000, 228000, 230000, 260000, 265000, 280000, 285000, 300000, 300000, 315000),
  House_Price_Score = c(10.00, 7.97, 7.81, 5.47, 5.08, 3.91, 3.52, 2.34, 2.34, 1.17),
  stringsAsFactors = FALSE
)

# 4. Table 4: Crime Score Table
table4_crime <- data.frame(
  Rank = 1:10,
  Town = c("Norwich", "Ipswich", "Great Yarmouth", "Lowestoft", "Sudbury", "Stowmarket", "King's Lynn", "Bury St Edmunds", "Dereham", "Fakenham"),
  Region = c("Norfolk", "Suffolk", "Norfolk", "Suffolk", "Suffolk", "Suffolk", "Norfolk", "Suffolk", "Norfolk", "Norfolk"),
  Drug_Crime = c("High", "High", "Medium", "Medium", "Low", "Low", "High", "High", "Medium", "Low"),
  Vehicle_Crime = c("High", "High", "Medium", "High", "Low", "Low", "Medium", "High", "Medium", "Low"),
  Total_Crime = c(56287, 42037, 33184, 44222, 13351, 12806, 30683, 35114, 25629, 14920),
  Crime_Score = c(10.00, 9.81, 9.66, 8.39, 8.24, 8.22, 8.16, 7.56, 4.87, 2.43),
  stringsAsFactors = FALSE
)

# Function to print tables nicely in the console
print_header <- function(title) {
  cat("\n", paste(rep("=", 60), collapse=""), "\n")
  cat(" ", title, "\n")
  cat(paste(rep("=", 60), collapse=""), "\n\n")
}

# Print tables to R Console
print_header("TABLE 1: OVERALL RECOMMENDATIONS")
print(table1_overall)

print_header("TABLE 2: INTERNET SPEED SCORE")
print(table2_internet)

print_header("TABLE 3: HOUSE PRICE SCORE")
print(table3_house_price)

print_header("TABLE 4: CRIME SCORE")
print(table4_crime)

# Save tables to a text file for easy copying
output_file <- "coursework_tables.txt"
sink(output_file)

print_header("TABLE 1: OVERALL RECOMMENDATIONS")
print(table1_overall)

print_header("TABLE 2: INTERNET SPEED SCORE")
print(table2_internet)

print_header("TABLE 3: HOUSE PRICE SCORE")
print(table3_house_price)

print_header("TABLE 4: CRIME SCORE")
print(table4_crime)

sink()

cat("\n>>> Tables printed above and successfully saved to 'coursework_tables.txt'. <<<\n")
