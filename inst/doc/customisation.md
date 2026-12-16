# Customising forestmodel for publication

## Headings and formatting

The default panels are a list. Change the desired panel heading or display
expression without modifying the fitted model.

```r
library(forestmodel)
fit <- lm(mpg ~ wt + factor(am), data = mtcars)
panels <- default_forest_panels(fit)
panels[[2]]$heading <- "Characteristic"
panels[[6]]$heading <- "Adjusted difference"
panels[[9]] <- forest_panel(width = .07, heading = "P value", hjust = 1,
  display = ifelse(is.na(p.value), "", format_p(p.value)))
format_p <- function(p) ifelse(p < .001, "<0.001", sprintf("%.3f", p))
forest_model(fit, panels = panels, funcs = list(format_p = format_p))
```

Use `theme_forest() + ggplot2::theme(text = ggplot2::element_text(family = "serif"))`
to set the text family. A font installed on the output device is required.

## Axis limits and breaks

Limits and breaks are in **coefficient units**, including when the displayed
axis is exponentiated. For a logistic or Cox model, use logarithms:

```r
fit <- survival::coxph(survival::Surv(time, status) ~ age + factor(sex),
                       data = survival::lung)
forest_model(fit, limits = log(c(.25, 4)), breaks = log(c(.25, .5, 1, 2, 4)))
```

An estimate outside the limits is omitted from the plotted points; intervals
that intersect the limits are clipped with arrows. Numerical text retains the
original estimates. An interval entirely outside the range has no visible
segment. Infinite CIs are excluded from geometry by default.

## Export at the intended size

The interactive device size is used when `recalculate_width = TRUE` or
`recalculate_height = TRUE`. To make a plot for a specific publication size,
open the intended graphics device before building, and specify both dimensions
in inches. Width is the full output width, not only the forest panel.

```r
width <- 21 / 2.54
height <- 14.8 / 2.54
grDevices::pdf("forest.pdf", width = width, height = height)
print(forest_model(fit, recalculate_width = width, recalculate_height = height))
grDevices::dev.off()
```

For PNG, open `grDevices::png(..., width = width, height = height, units = "in", res = 300)`
instead. Constructing the plot on the output device also avoids differences in
font metrics between screen and export devices. Alternatively, specify fixed
panel relative widths and set both recalculation arguments to FALSE.

## Multiple models and custom input

```r
models <- list("Age" = survival::coxph(survival::Surv(time, status) ~ age,
                                        data = survival::lung),
               "Sex" = survival::coxph(survival::Surv(time, status) ~ factor(sex),
                                        data = survival::lung))
forest_model(model_list = models, merge_models = TRUE,
             show_global_p = "aside", which_global_p = "waldtest")
```

Global significance tests assess the entire Cox model, not a single coefficient
in a multivariable model. Score is the default, and likelihood-ratio and Wald
tests can be selected. With no categorical reference row, the model-level test
appears on its own row so that the coefficient p-value stays intact.

To plot estimates calculated elsewhere, use the low-level API:

```r
rows <- data.frame(variable = c("Treatment A", "Treatment B"),
                   estimate = log(c(.8, 1.1)),
                   conf.low = log(c(.6, .9)),
                   conf.high = log(c(1.1, 1.4)))
panels <- list(forest_panel(width = .25, display = variable, heading = "Treatment"),
               forest_panel(width = .5, item = "forest", line_x = 0,
                            linetype = "dashed", heading = "Odds ratio"),
               forest_panel(width = .25, display = sprintf("%.2f (%.2f, %.2f)",
                 trans(estimate), trans(conf.low), trans(conf.high))))
panel_forest_plot(rows, panels = panels, trans = exp)
```
