# run_eda.R
# Script to generate exactly 18 plots for Exploratory Data Analysis using Absolute Paths

cat("=== Starting EDA Plot Generation ===\n")

# Project Root Directory
project_dir <- "C:/Users/ASUS/Desktop/Data Science for Developer project"
db_file <- file.path(project_dir, "property_analysis.db")
plots_dir <- file.path(project_dir, "plots")

# Verify database file size and existence
if (!file.exists(db_file) || file.info(db_file)$size < 1000000) {
  stop("\n[ERROR] Database file 'property_analysis.db' not found at: ", db_file, 
       "\nPlease run 'import_and_clean_data.R' first to create and populate the database.")
}

library(DBI)
library(RSQLite)
library(ggplot2)
library(dplyr)
library(tidyr)
library(fmsb)
library(scales)
library(stringr)

con <- dbConnect(SQLite(), db_file)
dir.create(plots_dir, showWarnings = FALSE)

# Color palettes
norfolk_colors <- c("#1f77b4", "#aec7e8", "#ff7f0e", "#ffbb78", "#2ca02c", "#98df8a", "#d62728")
suffolk_colors <- c("#9467bd", "#c5b0d5", "#8c564b", "#c49c94", "#e377c2", "#f7b6d2", "#7f7f7f")
dual_colors <- c("Norfolk" = "#008080", "Suffolk" = "#E67E22")

# Query data common tables
house_query <- "
  SELECT h.Price, h.Transfer_Date, p.TownName, p.DistrictName, d.CountyName 
  FROM HouseTransaction h
  JOIN Postcode p ON h.Postcode = p.Postcode
  JOIN District d ON p.DistrictName = d.DistrictName
"
house_data <- dbGetQuery(con, house_query)
house_data$Year <- substr(house_data$Transfer_Date, 1, 4)

# ==============================================================================
# SECTION 1: HOUSE PRICES (5 DIAGRAMS)
# ==============================================================================

# Diagram 1: Box plot of house prices in Norfolk (Year 2024)
cat("Generating Diagram 1...\n")
norfolk_2024 <- house_data %>% filter(CountyName == "Norfolk" & Year == "2024")
p1 <- ggplot(norfolk_2024, aes(x = DistrictName, y = Price, fill = DistrictName)) +
  geom_boxplot(alpha = 0.8, outlier.size = 0.5, outlier.color = "gray") +
  scale_y_log10(labels = label_comma()) +
  scale_fill_brewer(palette = "Blues") +
  labs(title = "Norfolk House Prices by District (2024)",
       subtitle = "Box plot of transaction prices (log scale)",
       x = "District", y = "Price (£)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")
ggsave(file.path(plots_dir, "diagram1_house_box_norfolk.png"), p1, width = 8, height = 6)
print(p1)

# Diagram 2: Box plot of house prices in Suffolk (Year 2024)
cat("Generating Diagram 2...\n")
suffolk_2024 <- house_data %>% filter(CountyName == "Suffolk" & Year == "2024")
p2 <- ggplot(suffolk_2024, aes(x = DistrictName, y = Price, fill = DistrictName)) +
  geom_boxplot(alpha = 0.8, outlier.size = 0.5, outlier.color = "gray") +
  scale_y_log10(labels = label_comma()) +
  scale_fill_brewer(palette = "Purples") +
  labs(title = "Suffolk House Prices by District (2024)",
       subtitle = "Box plot of transaction prices (log scale)",
       x = "District", y = "Price (£)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")
ggsave(file.path(plots_dir, "diagram2_house_box_suffolk.png"), p2, width = 8, height = 6)
print(p2)
# Diagram 3: Bar chart of average house prices in Norfolk (Year 2024)
cat("Generating Diagram 3...\n")
norfolk_avg_2024 <- norfolk_2024 %>%
  group_by(DistrictName) %>%
  summarise(AvgPrice = mean(Price, na.rm = TRUE))
p3 <- ggplot(norfolk_avg_2024, aes(x = reorder(DistrictName, AvgPrice), y = AvgPrice, fill = AvgPrice)) +
  geom_bar(stat = "identity", width = 0.7, alpha = 0.9) +
  scale_y_continuous(labels = label_comma()) +
  scale_fill_gradient(low = "#85C1E9", high = "#1B4F72") +
  labs(title = "Average House Price in Norfolk Districts (2024)",
       x = "District", y = "Average Price (£)", fill = "Avg Price") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave(file.path(plots_dir, "diagram3_house_bar_norfolk.png"), p3, width = 8, height = 6)

# Diagram 4: Bar chart of average house prices in Suffolk (Year 2024)
cat("Generating Diagram 4...\n")
suffolk_avg_2024 <- suffolk_2024 %>%
  group_by(DistrictName) %>%
  summarise(AvgPrice = mean(Price, na.rm = TRUE))
p4 <- ggplot(suffolk_avg_2024, aes(x = reorder(DistrictName, AvgPrice), y = AvgPrice, fill = AvgPrice)) +
  geom_bar(stat = "identity", width = 0.7, alpha = 0.9) +
  scale_y_continuous(labels = label_comma()) +
  scale_fill_gradient(low = "#D7BDE2", high = "#4A235A") +
  labs(title = "Average House Price in Suffolk Districts (2024)",
       x = "District", y = "Average Price (£)", fill = "Avg Price") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave(file.path(plots_dir, "diagram4_house_bar_suffolk.png"), p4, width = 8, height = 6)

# Diagram 5: Line chart of average house prices from 2021 to 2025 in both counties
cat("Generating Diagram 5...\n")
price_trend <- house_data %>%
  group_by(Year, CountyName) %>%
  summarise(AvgPrice = mean(Price, na.rm = TRUE), .groups = 'drop') %>%
  filter(Year %in% c("2021", "2022", "2023", "2024", "2025"))
p5 <- ggplot(price_trend, aes(x = as.numeric(Year), y = AvgPrice, color = CountyName, group = CountyName)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  scale_y_continuous(labels = label_comma()) +
  scale_color_manual(values = dual_colors) +
  labs(title = "House Price Trends (2021 - 2025)",
       subtitle = "Average house price over time",
       x = "Year", y = "Average Price (£)", color = "County") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank())
ggsave(file.path(plots_dir, "diagram5_house_line_counties.png"), p5, width = 8, height = 6)


# ==============================================================================
# SECTION 2: BROADBAND SPEED (4 DIAGRAMS)
# ==============================================================================

broadband_query <- "
  SELECT b.AvgDownload, b.MaxDownload, p.DistrictName, d.CountyName 
  FROM Broadband b
  JOIN Postcode p ON b.Postcode = p.Postcode
  JOIN District d ON p.DistrictName = d.DistrictName
"
broadband_data <- dbGetQuery(con, broadband_query)

# Diagram 6: Box plot of average download speed in Norfolk
cat("Generating Diagram 6...\n")
broadband_norfolk <- broadband_data %>% filter(CountyName == "Norfolk")
p6 <- ggplot(broadband_norfolk, aes(x = DistrictName, y = AvgDownload, fill = DistrictName)) +
  geom_boxplot(alpha = 0.8, outlier.size = 0.5, outlier.color = "gray") +
  scale_fill_brewer(palette = "Blues") +
  labs(title = "Broadband Download Speed in Norfolk by District",
       subtitle = "Box plot of average download speed (Mbit/s)",
       x = "District", y = "Download Speed (Mbit/s)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")
ggsave(file.path(plots_dir, "diagram6_broadband_box_norfolk.png"), p6, width = 8, height = 6)

# Diagram 7: Box plot of average download speed in Suffolk
cat("Generating Diagram 7...\n")
broadband_suffolk <- broadband_data %>% filter(CountyName == "Suffolk")
p7 <- ggplot(broadband_suffolk, aes(x = DistrictName, y = AvgDownload, fill = DistrictName)) +
  geom_boxplot(alpha = 0.8, outlier.size = 0.5, outlier.color = "gray") +
  scale_fill_brewer(palette = "Purples") +
  labs(title = "Broadband Download Speed in Suffolk by District",
       subtitle = "Box plot of average download speed (Mbit/s)",
       x = "District", y = "Download Speed (Mbit/s)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")
ggsave(file.path(plots_dir, "diagram7_broadband_box_suffolk.png"), p7, width = 8, height = 6)

# Diagram 8: Stacked Bar chart of download speeds in Norfolk
cat("Generating Diagram 8...\n")
broadband_stack_norfolk <- broadband_norfolk %>%
  group_by(DistrictName) %>%
  summarise(
    AvgDown = mean(AvgDownload, na.rm = TRUE),
    MaxDown = mean(MaxDownload, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  mutate(MaxDiff = MaxDown - AvgDown) %>%
  select(DistrictName, `Average Speed` = AvgDown, `Max Speed Margin` = MaxDiff) %>%
  pivot_longer(cols = c(`Average Speed`, `Max Speed Margin`), names_to = "SpeedType", values_to = "Speed")

p8 <- ggplot(broadband_stack_norfolk, aes(x = DistrictName, y = Speed, fill = SpeedType)) +
  geom_bar(stat = "identity", position = "stack", width = 0.7, alpha = 0.9) +
  scale_fill_manual(values = c("Average Speed" = "#1F77B4", "Max Speed Margin" = "#AEC7E8")) +
  labs(title = "Average vs Max Download Speed in Norfolk Districts",
       subtitle = "Stacked bar chart (total bar height represents maximum download speed)",
       x = "District", y = "Speed (Mbit/s)", fill = "Speed Category") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave(file.path(plots_dir, "diagram8_broadband_stack_norfolk.png"), p8, width = 8, height = 6)

# Diagram 9: Stacked Bar chart of download speeds in Suffolk
cat("Generating Diagram 9...\n")
broadband_stack_suffolk <- broadband_suffolk %>%
  group_by(DistrictName) %>%
  summarise(
    AvgDown = mean(AvgDownload, na.rm = TRUE),
    MaxDown = mean(MaxDownload, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  mutate(MaxDiff = MaxDown - AvgDown) %>%
  select(DistrictName, `Average Speed` = AvgDown, `Max Speed Margin` = MaxDiff) %>%
  pivot_longer(cols = c(`Average Speed`, `Max Speed Margin`), names_to = "SpeedType", values_to = "Speed")

p9 <- ggplot(broadband_stack_suffolk, aes(x = DistrictName, y = Speed, fill = SpeedType)) +
  geom_bar(stat = "identity", position = "stack", width = 0.7, alpha = 0.9) +
  scale_fill_manual(values = c("Average Speed" = "#9467BD", "Max Speed Margin" = "#C5B0D5")) +
  labs(title = "Average vs Max Download Speed in Suffolk Districts",
       subtitle = "Stacked bar chart (total bar height represents maximum download speed)",
       x = "District", y = "Speed (Mbit/s)", fill = "Speed Category") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave(file.path(plots_dir, "diagram9_broadband_stack_suffolk.png"), p9, width = 8, height = 6)


# ==============================================================================
# SECTION 3: CRIME RATE (5 DIAGRAMS)
# ==============================================================================

# Query Crime data directly from normalized table
crime_query <- "
  SELECT c.DistrictName, c.Month, c.CrimeType, c.CrimeCount, d.CountyName
  FROM Crime c
  JOIN District d ON c.DistrictName = d.DistrictName
"
crime_data <- dbGetQuery(con, crime_query)

# Query district population for calculating rate
pop_query <- "
  SELECT DistrictName, SUM(Population) as DistrictPopulation
  FROM Postcode
  GROUP BY DistrictName
"
district_pop <- dbGetQuery(con, pop_query)

# Merge crime data with population in R
crime_with_pop <- crime_data %>%
  left_join(district_pop, by = "DistrictName") %>%
  mutate(DistrictPopulation = ifelse(is.na(DistrictPopulation) | DistrictPopulation == 0, 100000, DistrictPopulation)) %>%
  mutate(CrimeRatePer10k = (CrimeCount / DistrictPopulation) * 10000)

# Diagram 10: Box plot of Drug Offences in Norfolk (2024)
cat("Generating Diagram 10...\n")
norfolk_drug_2024 <- crime_with_pop %>%
  filter(CountyName == "Norfolk" & grepl("2024", Month) & CrimeType == "Drugs")
p10 <- ggplot(norfolk_drug_2024, aes(x = DistrictName, y = CrimeRatePer10k, fill = DistrictName)) +
  geom_boxplot(alpha = 0.8) +
  scale_fill_brewer(palette = "Blues") +
  labs(title = "Drug Offense Rates in Norfolk Districts (2024)",
       subtitle = "Distribution of monthly crime rate per 10,000 residents",
       x = "District", y = "Monthly Drug Crimes / 10k People") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")
ggsave(file.path(plots_dir, "diagram10_crime_box_norfolk.png"), p10, width = 8, height = 6)

# Diagram 11: Box plot of Drug Offences in Suffolk (2024)
cat("Generating Diagram 11...\n")
suffolk_drug_2024 <- crime_with_pop %>%
  filter(CountyName == "Suffolk" & grepl("2024", Month) & CrimeType == "Drugs")
p11 <- ggplot(suffolk_drug_2024, aes(x = DistrictName, y = CrimeRatePer10k, fill = DistrictName)) +
  geom_boxplot(alpha = 0.8) +
  scale_fill_brewer(palette = "Purples") +
  labs(title = "Drug Offense Rates in Suffolk Districts (2024)",
       subtitle = "Distribution of monthly crime rate per 10,000 residents",
       x = "District", y = "Monthly Drug Crimes / 10k People") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")
ggsave(file.path(plots_dir, "diagram11_crime_box_suffolk.png"), p11, width = 8, height = 6)

# Diagram 12 & 13: Radar Charts for Vehicle Crime Rate (May 2024)
vehicle_crime_dist <- crime_with_pop %>%
  filter(Month == "2024-05" & CrimeType == "Vehicle crime")

# Norfolk Radar
cat("Generating Diagram 12 (Radar Norfolk)...\n")
norfolk_radar <- vehicle_crime_dist %>% filter(CountyName == "Norfolk")
norfolk_radar_data <- as.data.frame(t(norfolk_radar$CrimeRatePer10k))
colnames(norfolk_radar_data) <- norfolk_radar$DistrictName

max_val <- max(norfolk_radar_data) * 1.2
if (max_val == 0 || is.na(max_val)) max_val <- 1
norfolk_radar_data <- rbind(rep(max_val, ncol(norfolk_radar_data)), rep(0, ncol(norfolk_radar_data)), norfolk_radar_data)

png(file.path(plots_dir, "diagram12_crime_radar_norfolk.png"), width = 800, height = 600, res = 100)
radarchart(norfolk_radar_data, axistype = 1,
           pcol = "#1F77B4", pfcol = rgb(31/255, 119/255, 180/255, 0.4), plwd = 2,
           cglcol = "grey", cglty = 1, axislabcol = "grey", caxislabels = seq(0, max_val, length.out=5), cglwd = 0.8,
           vlcex = 1.0, title = "Norfolk Vehicle Crime Rate per 10k People (May 2024)")
dev.off()

# Suffolk Radar
cat("Generating Diagram 13 (Radar Suffolk)...\n")
suffolk_radar <- vehicle_crime_dist %>% filter(CountyName == "Suffolk")
suffolk_radar_data <- as.data.frame(t(suffolk_radar$CrimeRatePer10k))
colnames(suffolk_radar_data) <- suffolk_radar$DistrictName

max_val_s <- max(suffolk_radar_data) * 1.2
if (max_val_s == 0 || is.na(max_val_s)) max_val_s <- 1
suffolk_radar_data <- rbind(rep(max_val_s, ncol(suffolk_radar_data)), rep(0, ncol(suffolk_radar_data)), suffolk_radar_data)

png(file.path(plots_dir, "diagram13_crime_radar_suffolk.png"), width = 800, height = 600, res = 100)
radarchart(suffolk_radar_data, axistype = 1,
           pcol = "#9467BD", pfcol = rgb(148/255, 103/255, 189/255, 0.4), plwd = 2,
           cglcol = "grey", cglty = 1, axislabcol = "grey", caxislabels = seq(0, max_val_s, length.out=5), cglwd = 0.8,
           vlcex = 1.0, title = "Suffolk Vehicle Crime Rate per 10k People (May 2024)")
dev.off()

# Diagram 14: Line chart of drug offense rate (May 2023 - April 2026) in a single diagram
cat("Generating Diagram 14...\n")
drug_trend <- crime_with_pop %>%
  filter(CrimeType == "Drugs") %>%
  group_by(Month, CountyName) %>%
  summarise(
    TotalCrime = sum(CrimeCount, na.rm = TRUE),
    TotalPop = sum(DistrictPopulation, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  mutate(CrimeRate = (TotalCrime / TotalPop) * 10000) %>%
  filter(!is.na(Month) & Month != "") %>%
  mutate(Date = as.Date(paste0(Month, "-01"))) %>%
  arrange(Date)

p14 <- ggplot(drug_trend, aes(x = Date, y = CrimeRate, color = CountyName, group = CountyName)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  scale_color_manual(values = dual_colors) +
  scale_x_date(date_labels = "%b %Y", date_breaks = "4 months") +
  labs(title = "Monthly Drug Offense Rate Trends (May 2023 - Apr 2026)",
       subtitle = "Crime rate per 10,000 residents",
       x = "Month", y = "Drug Offense Rate (per 10k people)", color = "County") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave(file.path(plots_dir, "diagram14_crime_line_drugs.png"), p14, width = 8, height = 6)


# ==============================================================================
# SECTION 4: SCHOOLS (4 DIAGRAMS)
# ==============================================================================

school_query <- "
  SELECT s.SchoolName, s.Attainment8, s.AcademicYear, p.DistrictName, d.CountyName
  FROM School s
  JOIN Postcode p ON s.Postcode = p.Postcode
  JOIN District d ON p.DistrictName = d.DistrictName
"
school_data <- dbGetQuery(con, school_query)

# Diagram 15: Box plot of average Attainment 8 score in Norfolk (2023-2024)
cat("Generating Diagram 15...\n")
school_norfolk_2023 <- school_data %>%
  filter(CountyName == "Norfolk" & AcademicYear == "2023-2024")
p15 <- ggplot(school_norfolk_2023, aes(x = DistrictName, y = Attainment8, fill = DistrictName)) +
  geom_boxplot(alpha = 0.8) +
  scale_fill_brewer(palette = "Blues") +
  labs(title = "Attainment 8 Scores in Norfolk Districts (2023-2024)",
       x = "District", y = "Attainment 8 Score") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")
ggsave(file.path(plots_dir, "diagram15_school_box_norfolk.png"), p15, width = 8, height = 6)

# Diagram 16: Box plot of average Attainment 8 score in Suffolk (2023-2024)
cat("Generating Diagram 16...\n")
school_suffolk_2023 <- school_data %>%
  filter(CountyName == "Suffolk" & AcademicYear == "2023-2024")
p16 <- ggplot(school_suffolk_2023, aes(x = DistrictName, y = Attainment8, fill = DistrictName)) +
  geom_boxplot(alpha = 0.8) +
  scale_fill_brewer(palette = "Purples") +
  labs(title = "Attainment 8 Scores in Suffolk Districts (2023-2024)",
       x = "District", y = "Attainment 8 Score") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")
ggsave(file.path(plots_dir, "diagram16_school_box_suffolk.png"), p16, width = 8, height = 6)

# Diagram 17: Line chart of average attainment 8 score in Norfolk by district
cat("Generating Diagram 17...\n")
school_trend_norfolk <- school_data %>%
  filter(CountyName == "Norfolk") %>%
  group_by(AcademicYear, DistrictName) %>%
  summarise(AvgAtt8 = mean(Attainment8, na.rm = TRUE), .groups = 'drop')

p17 <- ggplot(school_trend_norfolk, aes(x = AcademicYear, y = AvgAtt8, color = DistrictName, group = DistrictName)) +
  geom_line(linewidth = 1.0) +
  geom_point(size = 2) +
  scale_color_brewer(palette = "Dark2") +
  labs(title = "Norfolk School Attainment 8 Trends (2021-2025)",
       x = "Academic Year", y = "Average Attainment 8 Score", color = "District") +
  theme_minimal()
ggsave(file.path(plots_dir, "diagram17_school_line_norfolk.png"), p17, width = 8, height = 6)

# Diagram 18: Line chart of average attainment 8 score in Suffolk by district
cat("Generating Diagram 18...\n")
school_trend_suffolk <- school_data %>%
  filter(CountyName == "Suffolk") %>%
  group_by(AcademicYear, DistrictName) %>%
  summarise(AvgAtt8 = mean(Attainment8, na.rm = TRUE), .groups = 'drop')

p18 <- ggplot(school_trend_suffolk, aes(x = AcademicYear, y = AvgAtt8, color = DistrictName, group = DistrictName)) +
  geom_line(linewidth = 1.0) +
  geom_point(size = 2) +
  scale_color_brewer(palette = "Set1") +
  labs(title = "Suffolk School Attainment 8 Trends (2021-2025)",
       x = "Academic Year", y = "Average Attainment 8 Score", color = "District") +
  theme_minimal()
ggsave(file.path(plots_dir, "diagram18_school_line_suffolk.png"), p18, width = 8, height = 6)

dbDisconnect(con)
cat("=== EDA Plot Generation Complete (18 plots created) ===\n")

