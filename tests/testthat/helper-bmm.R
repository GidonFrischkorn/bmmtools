# bmm's parameter table of a model or fit. `parameter_info()` replaces
# `parameters()`, deprecated in bmm 1.4.0 and removed in 1.6.0. A test that
# needs only the free parameter names uses `model_parameters()`.
bmm_parameter_info <- function(x, ...) {
  bmm::parameter_info(x, ...)
}

# a circular model's location is `mu1` on bmm 1.4.1 and `mu` from 1.5.0; read
# off the fixed parameters, where every build keeps it, and not through
# `location_parameter()`, so that a test of that function does not grade itself
location_of <- function(model) {
  intersect(c("mu", "mu1"), names(model$fixed_parameters))[[1L]]
}
