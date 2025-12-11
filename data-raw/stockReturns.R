## code to prepare `stockReturns` dataset goes here

stockReturns <- read.table(
  "data-raw/T8-4.DAT",
  header = FALSE,
  col.names = c(
    "JPMorgan",
    "Citibank",
    "WellsFargo",
    "RoyalDutchShell",
    "ExxonMobil"
  )
)

usethis::use_data(stockReturns, overwrite = TRUE)
