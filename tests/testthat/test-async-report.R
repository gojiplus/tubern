skip_if_not_installed("promises")
skip_if_not_installed("later")
skip_if_not_installed("webfakes")

await_report <- function(pending) {
  result <- new.env(parent = emptyenv())
  promises::then(
    pending, function(value) result$value <- value, function(error) result$error <- error
  )
  deadline <- Sys.time() + 10
  while (!length(result) && Sys.time() < deadline) later::run_now(0.05)
  if (!length(result)) stop("The test report did not settle in ten seconds.")
  if (!is.null(result$error)) stop(result$error)
  result$value
}

test_that("a delayed report leaves R free and resolves to the synchronous result", {
  app <- webfakes::new_app()
  app$get("/v2/reports", function(req, res) {
    required <- c("ids", "metrics", "startDate", "endDate")
    if (!setequal(names(req$query), required)) {
      return(res$set_status(400L)$send_json(list(error = "Unexpected report defaults")))
    }
    if (req$query$ids != "channel==MINE" || req$query$metrics != "views") {
      return(res$set_status(400L)$send_json(list(error = "Invalid query")))
    }
    Sys.sleep(0.25)
    res$send_json(list(
      kind = "youtubeAnalytics#resultTable",
      columnHeaders = list(list(name = "views", columnType = "METRIC", dataType = "INTEGER")),
      rows = list(list(12L))
    ), auto_unbox = TRUE)
  })
  server <- webfakes::new_app_process(app)
  withr::defer(server$stop())
  local_mocked_bindings(.api_base = server$url("/v2"))
  withr::local_options(google_token = fake_token())
  report <- get_report("channel==MINE", "views", "last_7_days")
  later::with_temp_loop({
    pending <- get_report("channel==MINE", "views", "last_7_days", async = TRUE)
    expect_true(promises::is.promise(pending))
    progress <- new.env()
    later::later(function() progress$ran <- TRUE, 0.02)
    actual <- await_report(pending)
    expect_true(progress$ran)
    expect_identical(actual, report)
    expect_equal(yt_as_data_frame(actual)$views, 12)
  })
})

test_that("background transient retries yield to the event loop and retain the account", {
  app <- webfakes::new_app()
  app$get("/v2/reports", local({
    attempts <- 0L
    function(req, res) {
      attempts <<- attempts + 1L
      if (attempts == 1L) return(res$set_status(503L)$send_json(list(error = "busy")))
      if (!identical(req$get_header("Authorization"), "Bearer x")) {
        return(res$set_status(401L)$send_json(list(error = "switched")))
      }
      res$send_json(list(attempts = attempts), auto_unbox = TRUE)
    }
  }))
  server <- webfakes::new_app_process(app)
  withr::defer(server$stop())
  local_mocked_bindings(.api_base = server$url("/v2"))
  withr::local_options(google_token = fake_token())
  later::with_temp_loop({
    pending <- get_report("channel==MINE", "views", "last_7_days", async = TRUE)
    options(google_token = NULL)
    progress <- new.env()
    later::later(function() progress$time <- Sys.time(), 0.1)
    result <- suppressMessages(await_report(pending))
    expect_gt(as.numeric(difftime(Sys.time(), progress$time, units = "secs")), 0.2)
    expect_equal(result$attempts, 2)
  })
})

test_that("rejected promises preserve query diagnostics and retry controls", {
  app <- webfakes::new_app()
  app$get("/v2/reports", local({
    attempts <- 0L
    function(req, res) {
      attempts <<- attempts + 1L
      status <- if (req$query$metrics == "views") 400L else 429L
      res$set_status(status)$send_json(list(
        error = list(errors = list(list(message = "The query is not supported."))),
        attempts = attempts
      ), auto_unbox = TRUE)
    }
  }))
  server <- webfakes::new_app_process(app)
  withr::defer(server$stop())
  local_mocked_bindings(.api_base = server$url("/v2"))
  withr::local_options(google_token = fake_token())
  later::with_temp_loop({
    error <- expect_error(
      await_report(get_report("channel==MINE", "views", "last_7_days", async = TRUE)),
      class = "tubern_parameter_error"
    )
    expect_match(conditionMessage(error), "views")
    expect_equal(error$status_code, 400)
    error <- expect_error(
      await_report(get_report(
        "channel==MINE", "likes", "last_7_days", async = TRUE, retry = FALSE
      )),
      class = "tubern_quota_error"
    )
    expect_equal(error$status_code, 429)
    expect_equal(error$api_error$attempts, 2)
  })
})

test_that("invalid asynchronous arguments fail before sending a request", {
  withr::local_options(google_token = NULL)
  expect_error(get_report("channel==MINE", "views", "last_7_days", async = NA), "async")
  expect_error(
    get_report("bad", "views", "last_7_days", async = TRUE), class = "tubern_parameter_error"
  )
  expect_error(get_report("channel==MINE", "views", "last_7_days", async = TRUE),
               class = "tubern_auth_error")
})
