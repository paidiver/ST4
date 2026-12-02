# Extracted from test-metrics.R:296

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "ST4", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
metrics_data <- function() {
  counts <- data.frame(
    image = c("t1", "t2", "t3", "t4"),
    a = c(3, 0, 1, 5),
    b = c(1, 0, 1, 0),
    c = c(0, 0, 1, 0),
    d = c(0, 0, 1, 0)
  )
  metadata <- data.frame(
    FileName = c("t1", "t2", "t3", "t4"),
    Area_seabed_m2 = c(2, 5, 8, 10)
  )
  st4_data(counts, metadata)
}
with_warnings <- function(expr) {
  msgs <- character(0)
  value <- withCallingHandlers(expr, warning = function(w) {
    msgs <<- c(msgs, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  list(value = value, warnings = msgs)
}

# test -------------------------------------------------------------------------
data("dune", package = "vegan", envir = environment())
meta <- data.frame(FileName = rownames(dune), Area_seabed_m2 = 1)
x <- st4_data(data.frame(site = rownames(dune), dune), meta)
