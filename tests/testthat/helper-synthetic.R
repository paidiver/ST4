# The synthetic survey shipped in inst/extdata, and its sand images
synthetic_survey <- function() {
  st4_data(system.file("extdata", "synthetic_counts.csv", package = "ST4"),
              system.file("extdata", "synthetic_metadata.csv", package = "ST4"))
}

synthetic_sand <- function() {
  get_stratum(define_strata(synthetic_survey(), "Substratum"), "sand")
}
