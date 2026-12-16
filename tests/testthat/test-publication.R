test_that("global Cox test defaults to score and selectable tests match summary", {
  d <- survival::lung
  d$sex <- factor(d$sex)
  fit <- survival::coxph(survival::Surv(time, status) ~ sex, d)
  for (test in c("sctest", "logtest", "waldtest")) {
    p <- forest_model(fit, show_global_p = "aside", which_global_p = test,
                     return_data = TRUE, recalculate_width = FALSE, recalculate_height = FALSE)
    r <- p$plot_data$forest_data
    expect_equal(r$p.value[r$reference], unname(summary(fit)[[test]][3L]))
    expect_true(grepl(global_p_label(test), eval_tidy(p$plot_data$panels[[8]]$display,
                                     c(as.list(r), trans = exp))[r$reference], fixed = TRUE))
  }
  r <- forest_model(fit, show_global_p = "aside", return_data = TRUE,
                    recalculate_width = FALSE, recalculate_height = FALSE)$plot_data$forest_data
  expect_equal(r$p.value[r$reference], unname(summary(fit)$sctest[3L]))
  numeric_fit <- survival::coxph(survival::Surv(time, status) ~ age, d)
  r <- forest_model(numeric_fit, show_global_p = "aside", return_data = TRUE,
                     recalculate_width = FALSE, recalculate_height = FALSE)$plot_data$forest_data
  expect_equal(r$p.value[1L], unname(broom::tidy(numeric_fit)$p.value))
  expect_true(any(grepl("Global p", r$variable)))
})

test_that("theme font family is applied to text and headings", {
  fit <- lm(mpg ~ wt + factor(am), mtcars)
  p <- forest_model(fit, theme = theme_forest() + ggplot2::theme(text = ggplot2::element_text(family = "serif")),
                    recalculate_width = FALSE, recalculate_height = FALSE)
  text_layers <- Filter(function(l) inherits(l$geom, "GeomText"), p$layers)
  expect_true(length(text_layers) > 0)
  expect_true(all(vapply(text_layers, function(l) identical(l$aes_params$family, "serif"), logical(1))))
})

test_that("model-list sections follow supplied order", {
  fits <- list(Z = lm(mpg ~ wt, mtcars), A = lm(mpg ~ hp, mtcars))
  p <- forest_model(model_list = fits, recalculate_width = FALSE, recalculate_height = FALSE)
  text_layers <- Filter(function(l) inherits(l$geom, "GeomText"), p$layers)
  d <- do.call(rbind, lapply(text_layers, function(l) l$data))
  d <- d[d$label %in% c("Z", "A"), ]
  expect_true(d$y[d$label == "Z"] > d$y[d$label == "A"])
})
