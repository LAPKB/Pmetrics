# Covariate interpolation in the data handed to the backend.
#
# The model declares carry-forward covariates (`interp("none")` in R models,
# `@carry_forward`/`@locf` in the DSL), but the backend takes the
# interpolation of each covariate from the data file: a covariate header
# ending in `!` is carried forward, any other covariate is interpolated
# linearly. Mark the carry-forward covariates of the model in the header of
# the backend's copy of the data so the model's declaration is honoured.
pm_mark_locf_covariates_csv <- function(path, info) {
  covs <- tolower(as.character(info$covariates))
  interp <- as.character(info$covariate_interpolation)
  locf <- covs[interp %in% c("locf", "carry_forward", "carryforward")]
  if (length(covs) == 0 || !file.exists(path)) {
    return(invisible(path))
  }
  lines <- readLines(path, warn = FALSE)
  header_line <- which(!startsWith(lines, "#"))[1]
  if (is.na(header_line)) {
    return(invisible(path))
  }
  header <- strsplit(lines[header_line], ",", fixed = TRUE)[[1]]
  # The model decides: a `!` already in the data is dropped from a model
  # covariate the model interpolates, and added to one it carries forward.
  bare <- sub("!$", "", header)
  is_cov <- tolower(bare) %in% covs
  new_header <- header
  new_header[is_cov] <- ifelse(tolower(bare[is_cov]) %in% locf, paste0(bare[is_cov], "!"), bare[is_cov])
  if (!identical(new_header, header)) {
    lines[header_line] <- paste(new_header, collapse = ",")
    writeLines(lines, path)
  }
  invisible(path)
}
