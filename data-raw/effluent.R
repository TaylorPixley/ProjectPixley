## code to prepare `effluent` dataset goes here

effluent <- read.table(
  "data-raw/T6-1.DAT",
  header = FALSE,
  col.names = c(
    "bod_commercial",
    "ss_commercial",
    "bod_state",
    "ss_state"
  )
)

str(effluent)

usethis::use_data(effluent, overwrite = TRUE)
