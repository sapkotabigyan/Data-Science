# test_query.R
library(DBI)
library(RSQLite)
library(dplyr)

con <- dbConnect(SQLite(), "property_analysis.db")

