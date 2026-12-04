# Internal helpers used to test the calculations behind metric_cv() and
# sample_size_data() directly.

# Each metric for every unit, with the ids in the first column
per_unit <- function(x, metrics = "richness", ...) {
  check_st4_data(x)
  values <- unit_metrics(x, as_metric_list(metrics), ...)
  out <- data.frame(id = rownames(st4_comm(x)), values, check.names = FALSE)
  names(out)[1] <- st4_settings(x)$id
  out
}

# Equation 1 for set CVs and deltas
sample_size <- function(cv = 50, delta, control = sample_size_control(), ...) {
  n_required(cv, delta, resolve_control(control, list(...), sample_size_control))
}
