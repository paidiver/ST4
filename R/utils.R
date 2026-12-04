# Input checks shared by the exported functions

check_positive <- function(x, name) {
  if (!is.numeric(x) || length(x) == 0 || anyNA(x) || any(x <= 0)) {
    stop("`", name, "` must be positive numbers.", call. = FALSE)
  }
}

# Numbers of at least `min`, such as a CV or delta of at least 0.1%
check_at_least <- function(x, name, min) {
  if (!is.numeric(x) || length(x) == 0 || anyNA(x) || any(x < min)) {
    stop("`", name, "` must be numbers of at least ", min, ".", call. = FALSE)
  }
}

check_probability <- function(x, name) {
  if (!is.numeric(x) || length(x) != 1 || is.na(x) || x <= 0 || x >= 1) {
    stop("`", name, "` must be a single number between 0 and 1.", call. = FALSE)
  }
}

check_count <- function(x, name, min) {
  if (!is.numeric(x) || length(x) != 1 || is.na(x) || x < min || x != round(x)) {
    stop("`", name, "` must be a single whole number, at least ", min, ".",
         call. = FALSE)
  }
}

# A single piece of text that is not empty or only spaces
check_text <- function(x, name) {
  if (!is.character(x) || length(x) != 1 || is.na(x) || !nzchar(trimws(x))) {
    stop("`", name, "` must be a single piece of text, and cannot be empty.",
         call. = FALSE)
  }
}

# Picking columns from a result (e.g. curves[, c("images", "median")]) keeps
# its class but drops its attributes. Print methods check for what they need
# with is_whole_result(), and print a plain data frame with print_plain() if
# anything is missing.
is_whole_result <- function(x, attrs, cols) {
  all(vapply(attrs, function(a) !is.null(attr(x, a)), logical(1))) &&
    all(cols %in% names(x))
}

# A result as a plain data frame for printing: the strata columns are left
# out (the stratum name stays), and so is the stratum when there is only one
result_table <- function(x) {
  df <- as.data.frame(unclass(x), stringsAsFactors = FALSE)
  attr(df, "strata_columns") <- NULL
  df <- df[setdiff(names(df), attr(x, "strata_columns"))]
  if ("stratum" %in% names(df) && length(unique(df$stratum)) == 1) {
    df$stratum <- NULL
  }
  df
}

print_plain <- function(x, ...) {
  print(as.data.frame(lapply(x, identity), check.names = FALSE,
                      row.names = row.names(x)), ...)
  invisible(x)
}

# `y` when `x` is NULL (base R has this from 4.4)
`%||%` <- function(x, y) if (is.null(x)) y else x
