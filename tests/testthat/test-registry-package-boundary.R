# Qualify the same load hook contract for a fixture and an optional real pack.
expect_pack_discovery <- function(package, lib, technique, step) {
  was_loaded <- isNamespaceLoaded(package)
  local_measure_registry()
  loadNamespace(package, lib.loc = lib)
  if (!was_loaded) {
    withr::defer(unloadNamespace(package))
  }

  packs <- measure_packs()
  expect_identical(packs$technique[packs$name == package], technique)
  steps <- measure_steps(packs = package)
  by_technique <- measure_steps(techniques = technique)
  expect_equal(by_technique[by_technique$pack_name == package, ], steps)
  expect_true(step %in% steps$step_name)
  expect_true(all(steps$step_name %in% getNamespaceExports(package)))

  if (!was_loaded) {
    unloadNamespace(package)
    expect_identical(measure_steps(packs = package), steps)
    loadNamespace(package, lib.loc = lib)
    expect_identical(measure_packs(), packs)
    expect_identical(measure_steps(packs = package), steps)
  }
}

test_that("an installed pack registers from its namespace load hook", {
  lib <- withr::local_tempdir()
  install_test_pack("measure.registry.fixture", lib)
  expect_false("measure.registry.fixture" %in% measure_packs()$name)
  expect_pack_discovery(
    "measure.registry.fixture",
    lib,
    "Fixture/Boundary",
    "step_registry_fixture"
  )

  local_measure_registry()
  loadNamespace("measure.registry.fixture", lib.loc = lib)
  withr::defer(unloadNamespace("measure.registry.fixture"))

  # Verify cross-package applicability metadata registration & evaluation (#233)
  steps_app <- measure_steps(
    packs = "measure.registry.fixture",
    include_applicability = TRUE
  )
  expect_s3_class(steps_app$applicability[[1L]], "measure_step_applicability")

  ml_two <- tibble::tibble(
    id = c("a", "b"),
    .measures = new_measure_list(list(
      new_measure_tbl(1:4, c(1, 2, 3, 4)),
      new_measure_tbl(1:4, c(2, 3, 4, 5))
    ))
  )
  res_two <- measure_applicable_steps(
    ml_two,
    packs = "measure.registry.fixture"
  )
  expect_identical(res_two$status, "applicable")

  ml_one <- ml_two[1L, , drop = FALSE]
  res_one <- measure_applicable_steps(
    ml_one,
    packs = "measure.registry.fixture"
  )
  expect_identical(res_one$status, "not_applicable")
  expect_identical(res_one$deciding_declaration, "input_structure.min_samples")
})

test_that("the optional measure.sec pack registers its exported SEC/GPC steps", {
  package <- "measure.sec"
  path <- find.package(package, quiet = TRUE)
  if (!length(path)) {
    skip("measure.sec is not installed")
  }
  expect_pack_discovery(
    package,
    dirname(path),
    "SEC/GPC",
    "step_sec_mw_averages"
  )
})
