step_registry_fixture <- function(recipe, ...) {
  measure::step_measure_center(recipe, ...)
}

# jarl-ignore unused_function: R invokes this hook when the fixture loads.
.onLoad <- function(libname, pkgname) {
  measure::register_measure_pack(
    pkgname,
    "Fixture/Boundary",
    version = "0.1.0",
    applicability = measure::measure_pack_applicability(
      data_formats = "measure_list",
      ndim = "1d",
      maturity = "stable"
    )
  )
  measure::register_measure_step(
    "step_registry_fixture",
    pkgname,
    "fixture",
    "Center the fixture measurements",
    applicability = measure::measure_step_applicability(
      data_format = "measure_list",
      ndim = "1d",
      min_samples = 2L,
      effect = "scale_variable",
      requires_before = "io",
      maturity = "stable"
    )
  )
}
