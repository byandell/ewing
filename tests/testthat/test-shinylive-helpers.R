test_that("demos/shinylive_helpers.R emits syntactically valid R for all 7 demos", {
  helper_path <- file.path("..", "..", "demos", "shinylive_helpers.R")
  if (!file.exists(helper_path)) {
    skip("demos/shinylive_helpers.R not available in installed test environment")
  }

  env <- new.env(parent = globalenv())
  sys.source(helper_path, envir = env)
  expect_true(is.function(env$render_standalone_app))

  apps <- c("five_plot_app", "five_show_app", "triangle_app", "temp_app",
            "hexmove_app", "sysethol_app", "isle_royale_app")

  for (app in apps) {
    out <- utils::capture.output(env$render_standalone_app(app))
    # Strip outer ```{shinylive-r}, #| directives, and closing ``` fence
    code_lines <- out[!grepl("^```|^#\\|", out)]
    expect_true(length(code_lines) > 10L, info = app)
    expect_no_error(parse(text = paste(code_lines, collapse = "\n")))
  }
})
