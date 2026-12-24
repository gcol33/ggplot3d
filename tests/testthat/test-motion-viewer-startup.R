test_that("viewer startup skips browser launch and debugging port failures", {
  skip_if_not_installed("chromote")
  failures <- c(error_stop_port_search = "Chrome debugging port not open after 10 seconds.",
                system_command_error = "Chrome executable cannot be launched",
                error_no_available_port = "Cannot find an available port. Please try again.")
  for (kind in names(failures)) {
    local_mocked_bindings(ChromoteSession = list(new = function(...) {
      rlang::abort(failures[[kind]], class = kind)
    }), .package = "chromote")
    condition <- tryCatch(viewer_browser_session(), skip = identity)
    expect_s3_class(condition, "skip")
    expect_match(conditionMessage(condition), "Headless Chrome cannot start:", fixed = TRUE)
    expect_match(conditionMessage(condition), failures[[kind]], fixed = TRUE)
  }
})

test_that("viewer startup returns working sessions and propagates other errors", {
  skip_if_not_installed("chromote")
  session <- new.env(parent = emptyenv())
  local_mocked_bindings(ChromoteSession = list(new = function(width, height) {
    session$size <- c(width, height)
    session
  }), .package = "chromote")
  expect_identical(viewer_browser_session(640, 360), session)
  expect_equal(session$size, c(640, 360))
  expect_identical(session$default_timeout, viewer_command_timeout)
  expect_gt(viewer_command_timeout, 10)
  local_mocked_bindings(ChromoteSession = list(new = function(...) {
    stop("Unexpected protocol error")
  }), .package = "chromote")
  expect_error(viewer_browser_session(), "Unexpected protocol error")
})

test_that("viewer startup draws the debugging port from an unseeded stream and keeps the caller's stream", {
  skip_if_not_installed("chromote")
  withr::local_preserve_seed()
  drawn <- NULL
  local_mocked_bindings(ChromoteSession = list(new = function(...) {
    drawn <<- sample.int(.Machine$integer.max, 1L)
    new.env(parent = emptyenv())
  }), .package = "chromote")
  set.seed(1)
  seeded <- sample.int(.Machine$integer.max, 2L)
  set.seed(1)
  viewer_browser_session()
  expect_false(drawn %in% seeded)
  expect_identical(sample.int(.Machine$integer.max, 2L), seeded)
})

test_that("viewer waits are bounded in seconds when one poll outlasts a minute", {
  now <- as.POSIXct("2026-01-01", tz = "UTC")
  polls <- 0L
  slow <- function() { polls <<- polls + 1L; now <<- now + 25; polls > 20L }
  expect_false(wait_until(slow, 30, interval = 0, clock = function() now))
  expect_identical(polls, 2L)
  now <- now + 1
  polls <- 0L
  stalled <- function() { polls <<- polls + 1L; now <<- now + 70; polls > 20L }
  expect_false(wait_until(stalled, 30, interval = 0, clock = function() now))
  expect_identical(polls, 1L)
  expect_true(wait_until(function() TRUE, 0))
})
