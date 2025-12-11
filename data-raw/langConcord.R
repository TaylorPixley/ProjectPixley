## code to prepare `langConcord` dataset goes here


vals <- scan("data-raw/T12-3.DAT")

length(vals)  # should be 66

p <- 11  # number of languages

# Start with a zero matrix
langConcord <- matrix(0, nrow = p, ncol = p)

# Fill LOWER triangle (diag = TRUE) with the values, in order
langConcord[lower.tri(langConcord, diag = TRUE)] <- vals

# Copy to upper triangle to make it symmetric
langConcord <- langConcord + t(langConcord) - diag(diag(langConcord))

# Add language names
languages <- c(
  "English", "Norwegian", "Danish", "Dutch", "German",
  "French", "Spanish", "Italian", "Polish", "Hungarian", "Finnish"
)

dimnames(langConcord) <- list(languages, languages)

str(langConcord)

usethis::use_data(langConcord, overwrite = TRUE)
