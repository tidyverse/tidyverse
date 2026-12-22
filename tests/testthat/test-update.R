test_that("tidyverse_deps ignores dependencies missing from available.packages()", {
  pkgs <- matrix(
    c(
      "tidyverse", "2.0.0", "", "cli, dplyr, missingdirect", "",
      "dplyr", "999.0.0", "", "rlang, missingrecursive", "",
      "rlang", "0.0.1", "", "", "",
      "uninstalledpkg", "1.2.3", "", "", ""
    ),
    ncol = 5,
    byrow = TRUE,
    dimnames = list(
      c("tidyverse", "dplyr", "rlang", "uninstalledpkg"),
      c("Package", "Version", "Depends", "Imports", "LinkingTo")
    )
  )

  local_mocked_bindings(
    available.packages = function(...) pkgs,
    .package = "utils"
  )

  expect_equal(
    tidyverse_deps(recursive = FALSE),
    tibble::tibble(
      package = "dplyr",
      cran = "999.0.0",
      local = as.character(utils::packageVersion("dplyr")),
      behind = TRUE
    ),
    ignore_attr = "names"
  )

  out_recursive <- tidyverse_deps(recursive = TRUE)
  expect_equal(out_recursive$package, c("dplyr", "rlang"))
  expect_equal(unname(out_recursive$cran), c("999.0.0", "0.0.1"))
  expect_equal(
    out_recursive$local,
    c(
      as.character(utils::packageVersion("dplyr")),
      as.character(utils::packageVersion("rlang"))
    )
  )
  expect_equal(unname(out_recursive$behind), c(TRUE, FALSE))

  pkgs_with_uninstalled <- pkgs
  pkgs_with_uninstalled["tidyverse", "Imports"] <- "dplyr, uninstalledpkg"
  pkgs <- pkgs_with_uninstalled

  out_uninstalled <- tidyverse_deps(recursive = FALSE)
  expect_equal(out_uninstalled$package, c("dplyr", "uninstalledpkg"))
  expect_equal(unname(out_uninstalled$cran), c("999.0.0", "1.2.3"))
  expect_equal(
    out_uninstalled$local,
    c(as.character(utils::packageVersion("dplyr")), "0")
  )
  expect_equal(unname(out_uninstalled$behind), c(TRUE, TRUE))
})

test_that("tidyverse_deps returns empty tibble when tidyverse is not in repos", {
  pkgs <- utils::available.packages(repos = character())
  local_mocked_bindings(
    available.packages = function(...) pkgs,
    .package = "utils"
  )

  expect_equal(
    tidyverse_deps(recursive = TRUE),
    tibble::tibble(
      package = character(),
      cran = character(),
      local = character(),
      behind = logical()
    )
  )
})
