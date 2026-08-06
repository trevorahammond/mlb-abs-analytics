# Load packages
library(DBI)
library(bigrquery)

# Connect to BigQuery
con <- dbConnect(
  bigrquery::bigquery(),
  project = "TrevorMlbAnalytics",
  dataset = "abs_2026_1st_half"
)

dbWriteTable(
  con,
  "challenges",
  challenge_data
)
