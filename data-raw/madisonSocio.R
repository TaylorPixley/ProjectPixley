## code to prepare `madisonSocio` dataset goes here

madisonSocio <- read.table(
  file = "data-raw/T8-5.DAT",
  header = FALSE,
  sep = "",
  col.names = c(
    "total_pop_thou",
    "prof_degree_pct",
    "employed_over16_pct",
    "govt_employed_pct",
    "median_home_value_100k"
  )
)

str(madisonSocio)
summary(madisonSocio)

usethis::use_data(madisonSocio, overwrite = TRUE)
