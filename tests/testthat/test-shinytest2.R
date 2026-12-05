library(shinytest2)
library(shiny)

# Use platform-neutral assertions where there is no native Shiny snapshot.
# The Windows fixtures still receive the original byte-for-byte checks.
shiny_table = function(value) {
  doc = xml2::read_html(value$html)
  table = xml2::xml_find_first(doc, "//table")
  rows = xml2::xml_find_all(table, "./tbody/tr[td and not(td[@colspan])]")
  list(
    headings = xml2::xml_text(xml2::xml_find_all(table, "./thead/tr/th"), trim = TRUE),
    rows = lapply(rows, function(row) {
      xml2::xml_text(xml2::xml_find_all(row, "./th|./td"), trim = TRUE)
    })
  )
}

expect_shiny_state = function(app, variant, checkpoint) {
  file = sprintf("apps-%03d.json", checkpoint)
  native_file = testthat::test_path("_snaps", variant, "shinytest2", file)
  if (identical(variant, "windows-4.6") || file.exists(native_file)) {
    app$expect_values()
    return(invisible(NULL))
  }

  reference_file = testthat::test_path("_snaps", "windows-4.6", "shinytest2", file)
  expected = jsonlite::read_json(reference_file, simplifyVector = FALSE)
  actual = app$get_values()
  controls = c(
    "numberfactors", "setseed", "seed", "model", "factortype2", "parallel",
    "results_panels", "evaltype", "glmfamily", "firth_correction", "adjust_alpha",
    "nsim", "parallel_eval_glm", "distribution", "censortype", "censorpoint",
    "nsim_surv", "alpha", "parallel_eval_surv", "conservative", "colorblind"
  )
  observed_controls = lapply(controls, function(name) {
    value = actual$input[[name]]
    # The snapshot serializer writes an unset Shiny numeric value as JSON null.
    if (length(value) == 1L && is.atomic(value) && is.na(value)) NULL else value
  })
  expected_controls = lapply(controls, function(name) expected$input[[name]])
  expect_equal(setNames(observed_controls, controls),
               setNames(expected_controls, controls), info = file)

  # Test result tables without relying on gt CSS, image hashes, or identical
  # random-design/Monte Carlo values on different operating systems.
  for (name in c("runmatrix", "powerresults", "powerresultsglm", "powerresultssurv")) {
    if (is.null(expected$output[[name]]$html)) {
      next
    }
    where = paste(file, name)
    expect_true(is.character(actual$output[[name]]$html), info = where)
    reference_table = shiny_table(expected$output[[name]])
    actual_table = shiny_table(actual$output[[name]])
    expect_equal(actual_table$headings, reference_table$headings, info = where)
    expect_equal(lengths(actual_table$rows), lengths(reference_table$rows), info = where)
    if (name == "runmatrix") {
      expect_equal(vapply(actual_table$rows, `[[`, "", 1L),
                   vapply(reference_table$rows, `[[`, "", 1L), info = where)
      # Design order and replicate allocation can vary with the optimizer.
      for (column in seq_along(reference_table$headings)[-1L]) {
        levels = function(rows) sort(unique(vapply(rows, `[[`, "", column)))
        expect_equal(levels(actual_table$rows), levels(reference_table$rows), info = where)
      }
    } else {
      expect_equal(lapply(actual_table$rows, `[`, 1:2),
                   lapply(reference_table$rows, `[`, 1:2), info = where)
      power = suppressWarnings(as.numeric(vapply(actual_table$rows, `[[`, "", 3L)))
      expect_true(all(is.finite(power) & power >= 0 & power <= 1), info = where)
    }
  }
  if (!is.null(expected$output$code$html)) {
    expect_match(actual$output$code$html, "gen_design", fixed = TRUE, info = file)
  }
  invisible(NULL)
}

test_that("{shinytest2} recording: apps", {
  options("in_skpr_test_environment" = TRUE)
  on.exit(options("in_skpr_test_environment" = NULL), add = TRUE)
  variant = platform_variant()
  app <- AppDriver$new(
    app_dir = testthat::test_path("apps"),
    screenshot_args = FALSE,
    expect_values_screenshot_args = FALSE,
    variant = variant,
    name = "apps",
    height = 923,
    width = 1619,
    timeout = 20 * 1000,
    wait = TRUE
  )
  on.exit(app$stop(), add = TRUE)
  checkpoint = 0L
  expect_state = function() {
    checkpoint <<- checkpoint + 1L
    expect_shiny_state(app, variant, checkpoint)
  }
  app$set_inputs(setseed = TRUE)
  app$set_inputs(seed = 5)
  app$click("submitbutton")
  app$wait_for_value(output = "runmatrix")
  expect_state()
  app$set_inputs(numberfactors = 2)
  app$set_inputs(numberfactors = 3)
  app$set_inputs(numberfactors = 4)
  app$set_inputs(numberfactors = 5)
  app$wait_for_idle(duration = 5000)

  app$click("submitbutton")
  app$wait_for_idle()
  app$wait_for_value(output = "runmatrix")

  expect_state()
  app$set_window_size(width = 1445, height = 839, wait = TRUE)
  app$wait_for_idle(duration = 1000)

  app$set_inputs(model = "~.  ")
  app$set_inputs(model = "~.  +")
  app$set_inputs(model = "~.  + ")
  app$set_inputs(model = "~.  + X")
  app$set_inputs(model = "~.  + X(")
  app$set_inputs(model = "~.  + ")
  app$set_inputs(model = "~.  + I(X")
  app$set_inputs(model = "~.  + I(X1")
  app$set_inputs(model = "~.  + I(X1^2")
  app$set_inputs(model = "~.  + I(X1^2)")
  app$set_inputs(model = "~.  + I(X1^2) + X1")
  app$set_inputs(model = "~.  + I(X1^2) + X1:X2")
  app$click("submitbutton")
  app$wait_for_value(output = "runmatrix")
  expect_state()
  app$set_inputs(factortype2 = "cat")
  app$click("submitbutton")
  expect_state()
  app$wait_for_value(output = "runmatrix")
  app$set_inputs(parallel = TRUE)
  app$click("submitbutton")
  expect_state()
  app$wait_for_value(output = "runmatrix")
  expect_state()

  app$set_inputs(results_panels = "eval")
  app$click("evalbutton")
  app$wait_for_value(output = "powerresults")

  expect_state()

  app$set_inputs(conservative = TRUE)
  app$click("evalbutton")
  app$wait_for_value(output = "powerresults")

  expect_state()

  app$set_inputs(evaltype = "glm")
  expect_state()

  app$set_inputs(adjust_alpha = TRUE)
  app$click("evalbutton")
  app$wait_for_value(output = "powerresultsglm")

  expect_state()

  app$set_inputs(parallel_eval_glm = TRUE)
  app$click("evalbutton")
  app$wait_for_value(output = "powerresultsglm")

  expect_state()

  app$set_inputs(glmfamily = "binomial")
  app$set_inputs(firth_correction = FALSE)
  app$set_inputs(adjust_alpha = FALSE)
  app$set_inputs(parallel_eval_glm = FALSE)
  app$click("evalbutton")
  app$wait_for_value(output = "powerresultsglm")
  expect_state()

  app$set_inputs(nsim = 10)
  app$set_inputs(firth_correction = TRUE)
  app$click("evalbutton")
  app$wait_for_value(output = "powerresultsglm")

  expect_state()

  app$set_inputs(adjust_alpha = TRUE)
  app$click("evalbutton")
  app$wait_for_value(output = "powerresultsglm")

  expect_state()

  app$set_inputs(parallel_eval_glm = TRUE)
  app$click("evalbutton", timeout_ = 20 * 1000)
  app$wait_for_value(output = "powerresultsglm")

  expect_state()

  app$set_inputs(glmfamily = "poisson")
  app$set_inputs(adjust_alpha = FALSE)
  app$set_inputs(parallel_eval_glm = FALSE)
  app$click("evalbutton", timeout_ = 20 * 1000)
  app$wait_for_value(output = "powerresultsglm")

  expect_state()

  app$set_inputs(adjust_alpha = TRUE)
  app$click("evalbutton", timeout_ = 20 * 1000)
  app$wait_for_value(output = "powerresultsglm")

  expect_state()

  app$set_inputs(parallel_eval_glm = TRUE)
  app$click("evalbutton", timeout_ = 20 * 1000)
  app$wait_for_value(output = "powerresultsglm")

  expect_state()

  app$set_inputs(glmfamily = "exponential")
  app$set_inputs(parallel_eval_glm = FALSE)
  app$set_inputs(adjust_alpha = FALSE)
  app$click("evalbutton", timeout_ = 20 * 1000)
  app$wait_for_value(output = "powerresultsglm")

  expect_state()

  app$set_inputs(adjust_alpha = TRUE)
  app$click("evalbutton", timeout_ = 20 * 1000)
  app$wait_for_value(output = "powerresultsglm")

  expect_state()

  app$set_inputs(parallel_eval_glm = TRUE)
  app$click("evalbutton", timeout_ = 20 * 1000)
  app$wait_for_value(output = "powerresultsglm")

  expect_state()

  app$set_inputs(evaltype = "surv")
  app$set_inputs(censorpoint = 1)
  app$set_inputs(nsim_surv = 10000)
  app$set_inputs(nsim_surv = 100)
  app$click("evalbutton", timeout_ = 30 * 1000)
  app$wait_for_value(output = "powerresultssurv")
  app$wait_for_idle()

  expect_state()

  app$set_inputs(censortype = "left")
  app$click("evalbutton", timeout_ = 20 * 1000)
  app$wait_for_value(output = "powerresultssurv")

  expect_state()

  app$set_inputs(censortype = "right")
  app$set_inputs(parallel_eval_surv = TRUE)
  app$click("evalbutton", timeout_ = 20 * 1000)
  app$wait_for_value(output = "powerresultssurv")

  expect_state()

  app$set_inputs(censortype = "left")
  app$click("evalbutton", timeout_ = 20 * 1000)
  app$wait_for_value(output = "powerresultssurv")

  expect_state()

  app$set_inputs(distribution = "exponential")
  app$set_inputs(parallel_eval_surv = FALSE)
  app$click("evalbutton", timeout_ = 20 * 1000)
  app$wait_for_value(output = "powerresultssurv")

  expect_state()

  app$set_inputs(censortype = "right")
  app$click("evalbutton", timeout_ = 20 * 1000)
  app$wait_for_value(output = "powerresultssurv")

  expect_state()

  app$set_inputs(exphigh = 3)
  app$set_inputs(exphigh = 4)
  app$set_inputs(exphigh = 5)
  app$click("evalbutton", timeout_ = 20 * 1000)
  app$wait_for_value(output = "powerresultssurv")

  expect_state()

  app$set_inputs(explow = 2)
  app$set_inputs(explow = 3)
  app$set_inputs(censorpoint = 2)
  app$set_inputs(censorpoint = 3)
  app$set_inputs(censorpoint = 4)
  app$set_inputs(censorpoint = 5)
  app$set_inputs(censorpoint = 6)
  app$set_inputs(censorpoint = 7)
  app$set_inputs(censorpoint = 8)
  app$set_inputs(censorpoint = 9)
  app$set_inputs(censorpoint = 10)
  app$click("evalbutton", timeout_ = 20 * 1000)
  app$wait_for_value(output = "powerresultssurv")

  expect_state()

  app$set_inputs(alpha = 0.2)
  app$set_inputs(alpha = 0.21)
  app$click("evalbutton", timeout_ = 20 * 1000)
  app$wait_for_value(output = "powerresultssurv")

  expect_state()

  app$set_inputs(parallel_eval_surv = TRUE)
  app$click("evalbutton", timeout_ = 20 * 1000)
  app$wait_for_value(output = "powerresultssurv")

  expect_state()

  app$set_inputs(results_panels = "code")
  app$set_inputs(distribution = "gaussian")
  app$set_inputs(distribution = "lognormal")
  app$set_inputs(distribution = "exponential")
  app$set_inputs(censortype = "left")
  app$set_inputs(colorblind = TRUE)
  app$set_inputs(colorblind = FALSE)
  app$set_inputs(explow = 2)
  app$set_inputs(explow = 1)
  app$set_inputs(evaltype = "glm")
  app$set_inputs(explow = 2)
  app$set_inputs(explow = 3)
  app$set_inputs(exphigh = 4)
  app$set_inputs(exphigh = 3)
  app$set_inputs(nsim = 101)
  app$set_inputs(nsim = 102)
  app$set_inputs(nsim = 103)
  app$set_inputs(nsim = 104)
  app$set_inputs(adjust_alpha = FALSE)
  app$set_inputs(adjust_alpha = TRUE)
  app$set_inputs(adjust_alpha = FALSE)
  app$set_inputs(adjust_alpha = TRUE)
  app$set_inputs(adjust_alpha = FALSE)
  app$set_inputs(parallel_eval_glm = FALSE)
  app$set_inputs(parallel_eval_glm = TRUE)
  app$set_inputs(alpha = 0.14)
  app$set_inputs(numberfactors = 6)
  app$set_inputs(numberfactors = 7)
  app$set_inputs(numberfactors = 8)
  expect_state()
  app$set_inputs(results_panels = "eval")
  app$set_inputs(results_panels = "design")
})
