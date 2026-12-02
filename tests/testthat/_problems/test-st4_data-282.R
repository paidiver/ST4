# Extracted from test-st4_data.R:282

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "ST4", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
counts_df <- function() {
  data.frame(
    image = c("t1", "t2", "t3"),
    asterias = c(2, 0, 1),
    cerianthid = c(0, 3, 1)
  )
}
metadata_df <- function() {
  data.frame(
    FileName = c("t3", "t1", "t2"),
    Area_seabed_m2 = c(7.1, 7.4, 6.9),
    Substratum = c("sand", "hard", "sand")
  )
}
ifdo_file <- function(name) {
  system.file("extdata", paste0("synthetic_ifdo_", name, ".xlsx"),
              package = "ST4")
}

# test -------------------------------------------------------------------------
ann <- data.frame(`image-filename` = c("t1", "t1", "t2", "t3"),
                    `annotation-label-name` = c("asterias", "asterias",
                                                "cerianthid", "asterias"),
                    check.names = FALSE)
x <- st4_data(ann, metadata_df())
expect_equal(x$FileName, c("t3", "t1", "t2"))
expect_equal(st4_comm(x)[c("t1", "t2", "t3"), "asterias"],
               c(t1 = 2, t2 = 0, t3 = 1))
expect_equal(st4_comm(x)[c("t1", "t2", "t3"), "cerianthid"],
               c(t1 = 0, t2 = 1, t3 = 0))
x <- st4_data(ann, metadata_df(),
                labels = c("asterias", "cerianthid", "ophiuroid"))
expect_equal(unname(st4_comm(x)[, "ophiuroid"]), c(0, 0, 0))
ann$`image-filename`[4] <- "t9"
expect_error(st4_data(ann, metadata_df()), "not in the metadata: t9")
