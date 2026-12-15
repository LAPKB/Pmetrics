# Covariate interpolation in the data handed to the backend.
#
# The model declares carry-forward covariates (`interp("none")` in R models,
# `@carry_forward`/`@locf` in the DSL), but the backend takes the
# interpolation of each covariate from the data file: a covariate header
# ending in `!` is carried forward, any other covariate is interpolated
# linearly. Mark the carry-forward covariates of the model in the header of
# the backend's copy of the data so the model's declaration is honoured.
pm_mark_locf_covariates_csv <- function(path, info) {
  covs <- as.character(info$covariates)
  interp <- as.character(info$covariate_interpolation)
  locf <- tolower(covs[interp %in% c("locf", "carry_forward", "carryforward")])
  if (length(locf) == 0 || !file.exists(path)) {
    return(invisible(path))
  }
  lines <- readLines(path, warn = FALSE)
  header_line <- which(!startsWith(lines, "#"))[1]
  if (is.na(header_line)) {
    return(invisible(path))
  }
  header <- strsplit(lines[header_line], ",", fixed = TRUE)[[1]]
  mark <- tolower(header) %in% locf
  if (any(mark)) {
    header[mark] <- paste0(header[mark], "!")
    lines[header_line] <- paste(header, collapse = ",")
    writeLines(lines, path)
  }
  invisible(path)
}
