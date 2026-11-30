test_that("log_event records entries, dedupes and bumps log_signal", {
  s <- PHRSession$new(project_name = "log_test")
  shiny::isolate({
    before <- s$log_signal()()
    s$log_event("error", "Mod: X", "[PHR::Error] boom")
    s$log_event("error", "Mod: X", "[PHR::Error] boom")
    expect_equal(s$log_signal()(), before + 1L)
  })
  log_df <- s$get(field = "..change_log")
  expect_equal(sum(log_df$log_message == "[PHR::Error] boom"), 1L)
  expect_equal(log_df$level[log_df$log_message == "[PHR::Error] boom"], "error")
})

test_that("registered sink forwards phrutils events to the domain's PHRSession", {
  iphra_register_log_sink()
  on.exit(phrutils::phr_set_log_sink(NULL), add = TRUE)
  s <- PHRSession$new(project_name = "sink_test")
  domain <- shiny::MockShinySession$new()
  domain$userData$phr_session <- s
  shiny::withReactiveDomain(domain, {
    suppressWarnings(suppressMessages(phrutils::phr_warning("heads up", origin = "Mod: Y")))
    phrutils::phr_try_step(stop("bad"), step = "Mod: Y/Step")
  })
  log_df <- s$get(field = "..change_log")
  expect_true(any(log_df$level == "warning" & grepl("heads up", log_df$log_message)))
  expect_true(any(log_df$level == "error" & grepl("bad", log_df$log_message)))
})
