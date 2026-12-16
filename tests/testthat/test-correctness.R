fixed_forest <- function(fit, ...) {
  forest_model(fit, return_data = TRUE, recalculate_width = FALSE,
               recalculate_height = FALSE, ...)
}

test_that("interaction and multi-column terms are not silently lost", {
  d <- mtcars
  d$am <- factor(d$am)
  d$cyl <- factor(d$cyl)
  set.seed(42)
  g <- data.frame(x = rnorm(300), group = factor(rep(1:3, each = 100)),
                  y = rbinom(300, 1, 0.5))
  for (fit in list(lm(mpg ~ wt * am + cyl, d),
                   glm(y ~ x * group, binomial(), g),
                   lm(mpg ~ splines::ns(wt, 3) + am, d))) {
    r <- fixed_forest(fit)$plot_data$forest_data
    coefficients <- setdiff(names(coef(fit)), "(Intercept)")
    expect_setequal(r$term[!is.na(r$term)], coefficients)
    expect_equal(r$estimate[match(coefficients, r$term)], unname(coef(fit)[coefficients]))
  }
  fit <- survival::coxph(survival::Surv(time, status) ~ age * ph.karno,
                         data = survival::lung)
  r <- fixed_forest(fit)$plot_data$forest_data
  expect_true("age:ph.karno" %in% r$term)
})

test_that("factor coding identifies actual references, never invents one", {
  d <- mtcars
  d$cyl <- factor(d$cyl)
  contrasts(d$cyl) <- contr.treatment(3, base = 2)
  fit <- lm(mpg ~ cyl, d)
  r <- fixed_forest(fit)$plot_data$forest_data
  expect_equal(r$level[r$reference], "6")
  expect_equal(r$n[r$reference], sum(d$cyl == "6"))
  contrasts(d$cyl) <- contr.sum(3)
  r <- fixed_forest(lm(mpg ~ cyl, d))$plot_data$forest_data
  expect_false(any(r$reference))
  expect_true(all(is.na(r$n)))
  expect_setequal(r$term, c("cyl1", "cyl2"))
})

test_that("Cox counting process time and factor labels refer to analysis rows", {
  set.seed(5)
  d <- data.frame(start = rep(c(0, 2), 30), stop = rep(c(2, 5), 30),
                  event = rep(c(0, 1), 30), arm = factor(rep(c("A", "B"), each = 30)),
                  age = rnorm(60))
  attr(d$arm, "label") <- "Treatment arm"
  fit <- survival::coxph(survival::Surv(start, stop, event) ~ arm + age, data = d)
  r <- fixed_forest(fit)$plot_data$forest_data
  expect_true("Treatment arm" %in% r$variable)
  arm <- r[r$term_label == "arm", ]
  expect_equal(arm$n, c(30, 30))
  expect_equal(arm$person_time, c(75, 75))
  expect_equal(arm$n_events, c(15, 15))
  age <- r[r$term_label == "age", ]
  expect_equal(age$person_time, 150)
  expect_equal(age$n_events, 30)
})

test_that("continuous-only Cox fit provides event data for custom panels", {
  fit <- survival::coxph(survival::Surv(time, status) ~ age, data = survival::lung)
  r <- fixed_forest(fit)$plot_data$forest_data
  expect_equal(r$n_events, fit$nevent)
  expect_equal(r$person_time, sum(stats::model.response(stats::model.frame(fit))[, "time"]))
})

test_that("extreme intervals and zero-width ranges have valid axes", {
  expect_true(all(is.finite(forest_axis_breaks(c(-1000, 1000), exp))))
  expect_true(all(is.finite(forest_axis_limits(0, 0, 0, NULL, 0, TRUE))))
  expect_true(all(is.finite(forest_axis_limits(NA_real_, -Inf, Inf, NULL, 0, TRUE))))
  expect_error(forest_axis_limits(0, 0, 0, c(2, 1), 0, TRUE), "increasing")
  d <- data.frame(estimate = c(0, 1000), conf.low = c(-.1, -1000),
                  conf.high = c(.1, 1000))
  panels <- list(forest_panel(width = .7, item = "forest", line_x = 0, heading = "Estimate"), forest_panel(width = .3, display = estimate))
  p <- panel_forest_plot(d, panels = panels, trans = exp,
                         recalculate_width = FALSE, recalculate_height = FALSE)
  expect_true(length(ggplot2::ggplot_build(p)$data) > 0)
})

test_that("explicit limits clip graphical estimates and intervals, not text", {
  d <- data.frame(estimate = c(0, 10, -10, 15), conf.low = c(-.5, -.5, -20, 12),
                  conf.high = c(.5, 20, .5, 20))
  panels <- list(forest_panel(width = .7, item = "forest", line_x = 0, heading = "Estimate"), forest_panel(width = .3, display = estimate))
  p <- panel_forest_plot(d, panels = panels, limits = c(-1, 1),
                         recalculate_width = FALSE, recalculate_height = FALSE)
  point <- Filter(function(l) inherits(l$geom, "GeomPoint"), p$layers)[[1]]$data
  expect_equal(point$x, c(0, NA, NA, NA))
  expect_identical(p$data$estimate, d$estimate)
  seg <- Filter(function(l) inherits(l$geom, "GeomSegment") && "xmin2" %in% names(l$data), p$layers)
  expect_true(length(seg) >= 2)
  for (layer in seg) {
    expect_true(all(layer$data$xmin2 >= -1, na.rm = TRUE))
    expect_true(all(layer$data$xmax2 <= 1, na.rm = TRUE))
  }
})
