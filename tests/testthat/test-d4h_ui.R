
test_that("d4h_ui finds the shiny app directory", {
  app_dir <- system.file("shiny", package = "data4health")
  expect_gt(nchar(app_dir), 0)
  expect_true(dir.exists(app_dir))
  expect_true(file.exists(file.path(app_dir, "app.R")))
})

test_that("d4h_ui() calls runApp with the correct directory", {
  local_mocked_bindings(
    runApp = function(app_dir, ...) app_dir,  # return path instead of launching
    .package = "shiny"
  )

  result <- d4h_ui()
  expect_true(dir.exists(result))
  expect_true(file.exists(file.path(result, "app.R")))
})

test_that("d4h_ui renders correctly on load", {
  skip_on_cran()
  app <- shinytest2::AppDriver$new(
    app_dir = system.file("shiny", package = "data4health"),
    name = "d4h-initial-render",
    variant = shinytest2::platform_variant(),
    load_timeout = 60000
  )
  app$wait_for_idle()
  app$expect_screenshot()
  app$stop()
})

### END
