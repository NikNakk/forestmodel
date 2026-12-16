continuous_fixture <- function() {
  x <- seq(20, 90, length.out = 140)
  data.frame(age = x, group = factor(rep(c("A", "B"), 70)),
             y = 4 - (x - 55)^2 / 400 + sin(x) / 2,
             binary = as.integer(sin(x) + cos(x / 10) > 0))
}

continuous_plot <- function(fit, spec, ...) {
  forest_model(fit, continuous = list(age = spec), return_data = TRUE,
               recalculate_width = FALSE, recalculate_height = FALSE, ...)
}

test_that("linear contrasts use covariance and residual t inference", {
  d <- continuous_fixture()
  fit <- lm(y ~ age + group, data = d)
  result <- continuous_plot(fit, forest_continuous(at = c(30, 50, 70), reference = 50))
  rows <- result$plot_data$forest_data
  r <- rows[which(rows$row_type == "continuous_contrast"), ]
  delta <- r$continuous_value - 50
  expect_equal(r$estimate, unname(coef(fit)["age"]) * delta)
  expect_equal(r$std.error, sqrt(vcov(fit)["age", "age"]) * abs(delta))
  expect_equal(r$conf.high, r$estimate + qt(.975, df.residual(fit)) * r$std.error)
  expect_equal(r$estimate[r$reference], 0)
  expect_true(all(is.na(r$n)))
  h <- rows[which(rows$row_type == "continuous_heading"), ]
  expect_equal(h$n, nrow(d))
  expect_equal(h$p.global, unname(summary(fit)$coefficients["age", "Pr(>|t|)"]))
  expect_true("group" %in% rows$term_label)
})

test_that("natural splines and orthogonal polynomials preserve fitted basis", {
  d <- continuous_fixture()
  for (fit in list(lm(y ~ splines::ns(age, df = 4) + group, data = d),
                   lm(y ~ poly(age, 3) + group, data = d),
                   lm(y ~ age + I(age^2) + group, data = d))) {
    grid <- data.frame(age = c(25, 50, 80), group = factor("A", levels = levels(d$group)))
    tt <- delete.response(terms(fit))
    X <- model.matrix(tt, model.frame(tt, grid, xlev = fit$xlevels), contrasts.arg = fit$contrasts)
    C <- sweep(X, 2, X[2, ], "-")
    result <- continuous_plot(fit, forest_continuous(at = grid$age, reference = 50),
                              continuous_data = d)
    rows <- result$plot_data$forest_data
    r <- rows[which(rows$row_type == "continuous_contrast"), ]
    expect_equal(r$estimate, unname(predict(fit, grid) - predict(fit, grid)[2]), tolerance = 1e-10)
    expect_equal(r$std.error, unname(sqrt(diag(C %*% vcov(fit) %*% t(C)))), tolerance = 1e-9)
    expect_equal(sum(rows$row_type == "continuous_heading", na.rm = TRUE), 1)
  }
})

test_that("logistic contrasts remain on link scale before exponentiation", {
  d <- continuous_fixture()
  fit <- glm(binary ~ splines::ns(age, 3) + group, binomial(), data = d)
  grid <- data.frame(age = c(30, 50, 80), group = factor("A", levels = levels(d$group)))
  p <- continuous_plot(fit, forest_continuous(at = grid$age, reference = 50))
  r <- p$plot_data$forest_data
  r <- r[which(r$row_type == "continuous_contrast"), ]
  pred <- predict(fit, grid, type = "link")
  expect_equal(r$estimate, unname(pred - pred[2]))
  expect_identical(p$plot_data$trans, exp)
  expect_equal(exp(r$estimate[r$reference]), 1)
})

test_that("Cox contrasts correspond to relative linear predictors", {
  d <- continuous_fixture()
  d$time <- seq_len(nrow(d)) %% 29 + 1
  d$status <- as.integer(seq_len(nrow(d)) %% 3 != 0)
  fit <- survival::coxph(survival::Surv(time, status) ~ splines::ns(age, 3) + group,
                         data = d, model = TRUE)
  grid <- data.frame(age = c(30, 50, 80), group = factor("A", levels = levels(d$group)))
  p <- continuous_plot(fit, forest_continuous(at = grid$age, reference = 50))
  r <- p$plot_data$forest_data
  r <- r[which(r$row_type == "continuous_contrast"), ]
  pred <- predict(fit, grid, type = "lp")
  expect_equal(r$estimate, unname(pred - pred[2]), tolerance = 1e-8)
  expect_identical(p$plot_data$trans, exp)
})

test_that("subset, missingness and supplied covariance are handled", {
  d <- continuous_fixture()
  d$y[4] <- NA
  fit <- lm(y ~ splines::ns(age, 3) + group, data = d, subset = age > 25)
  s <- forest_continuous(at = c(30, 50, 80), reference = 50)
  a <- continuous_plot(fit, s)$plot_data$forest_data
  b <- continuous_plot(fit, s, continuous_vcov = vcov(fit) * 4)$plot_data$forest_data
  expect_equal(b$std.error[which(b$row_type == "continuous_contrast")], 2 * a$std.error[which(a$row_type == "continuous_contrast")])
  expect_equal(a$n[which(a$row_type == "continuous_heading")], nobs(fit))
  changed <- d
  changed$age <- changed$age + 1
  expect_error(continuous_plot(fit, s, continuous_data = changed), "does not reproduce")
  expect_error(continuous_plot(lm(y ~ age * group, d), s), "Interactions")
  expect_error(forest_continuous(reference = NA_real_), "reference")
})

test_that("curve geometry stays aligned with tick rows and common null axis", {
  d <- continuous_fixture()
  fit <- lm(y ~ splines::ns(age, 4) + group, data = d)
  p <- continuous_plot(fit, forest_continuous(at = seq(20, 80, 15), reference = 50,
                                              display = "curve", n_points = 21))
  rows <- p$plot_data$forest_data
  curve <- rows$.curve[[which(vapply(rows$.curve, is.data.frame, logical(1)))]]
  expect_equal(curve$estimate[curve$reference], 0)
  expect_equal(curve$conf.low[curve$reference], 0)
  path_idx <- which(vapply(p$plot$layers, function(l) identical(class(l$geom)[1L], "GeomPath"), logical(1)))
  polygon_idx <- which(vapply(p$plot$layers, function(l) inherits(l$geom, "GeomPolygon"), logical(1)))
  expect_length(path_idx, 1)
  expect_length(polygon_idx, 1)
  path <- p$plot$layers[[path_idx]]$data
  ribbon <- p$plot$layers[[polygon_idx]]$data
  expect_equal(path$x, curve$estimate)
  tick_y <- nrow(rows) + 1 - which(rows$row_type == "curve_tick")
  expect_equal(range(path$y), range(tick_y))
  text <- dplyr::bind_rows(lapply(Filter(function(l) inherits(l$geom, "GeomText"),
                                         p$plot$layers), function(l) l$data))
  expect_true(all(rows$level[which(rows$row_type == "curve_tick")] %in% text$label))
  expect_true(any(grepl("^Overall:", text$label)))

  expect_equal(path$y[curve$reference], mean(range(tick_y)))
  expect_equal(ribbon$x, c(curve$conf.low, rev(curve$conf.high)))
  expect_equal(nrow(ribbon), 2L * nrow(curve))
  expect_true(length(ggplot2::ggplot_build(p$plot)$data) > 0L)
  expect_error(continuous_plot(fit, forest_continuous(at = c(20, 30, 80), display = "curve")), "equally spaced")
  expect_error(continuous_plot(fit, forest_continuous(at = c(20, 50, 80), display = "curve"),
                               limits = c(-.1, .1)), "entire continuous confidence band")
})

test_that("unconfigured plots preserve existing rows and layer data", {
  d <- continuous_fixture()
  fit <- lm(y ~ age + group, d)
  a <- forest_model(fit, return_data = TRUE, recalculate_width = FALSE, recalculate_height = FALSE)
  b <- forest_model(fit, return_data = TRUE, continuous = NULL, recalculate_width = FALSE, recalculate_height = FALSE)
  expect_identical(a$plot_data$forest_data, b$plot_data$forest_data)
  expect_equal(ggplot2::ggplot_build(a$plot)$data, ggplot2::ggplot_build(b$plot)$data)
})

test_that("multiple curves occupy distinct blocks and can be redrawn from plot_data", {
  d <- continuous_fixture()
  d$other <- cos(d$age) + d$age / 10
  fit <- lm(y ~ splines::ns(age, 3) + other + group, d)
  p <- forest_model(fit, continuous = list(
    age = forest_continuous(display = "curve"),
    other = forest_continuous(display = "curve")
  ), return_data = TRUE, recalculate_width = FALSE, recalculate_height = FALSE)
  layer <- p$plot$layers[[which(vapply(p$plot$layers, function(l) identical(class(l$geom)[1L], "GeomPath"), logical(1)))]]
  ranges <- lapply(split(layer$data$y, layer$data$group), range)
  expect_length(ranges, 2)
  expect_true(ranges[[1]][1] > ranges[[2]][2])
  expect_equal(ggplot2::ggplot_build(do.call(panel_forest_plot, p$plot_data))$data,
               ggplot2::ggplot_build(p$plot)$data)
})

test_that("conditional spline contrasts use the interaction design columns", {
  d <- continuous_fixture()
  d$y <- d$y + as.integer(d$group == "B") * d$age / 20
  fit <- lm(y ~ splines::ns(age, 3) * group, d)
  spec <- forest_continuous(at = c(30, 50, 70), reference = 50, by = "group")
  rows <- continuous_plot(fit, spec)$plot_data$forest_data
  for (g in levels(d$group)) {
    r <- rows[which(rows$row_type == "continuous_contrast" &
                      rows$continuous_condition == paste0("group=", g)), ]
    grid <- data.frame(age = c(30, 50, 70), group = factor(g, levels = levels(d$group)))
    pred <- predict(fit, grid)
    expect_equal(r$estimate, unname(pred - pred[2L]), tolerance = 1e-9)
    tt <- delete.response(terms(fit))
    X <- model.matrix(tt, model.frame(tt, grid, xlev = fit$xlevels), contrasts.arg = fit$contrasts)
    C <- sweep(X, 2, X[2, ], "-")
    expect_equal(r$std.error, unname(sqrt(diag(C %*% vcov(fit) %*% t(C)))), tolerance = 1e-9)
  }
  expect_equal(sum(rows$row_type == "continuous_heading", na.rm = TRUE), 2)
  expect_error(continuous_plot(fit, forest_continuous()), "require explicit condition")
})
