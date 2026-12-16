#' Specify how to display a continuous predictor
#'
#' @param at Numeric values for contrasts, or equally spaced tick values for a
#'   curve. Defaults to five equally spaced values over the observed range.
#' @param reference Reference value (defaults to the observed median).
#' @param display Display individual contrasts or a continuous curve.
#' @param label Optional variable label.
#' @param conf.level Confidence level for pointwise Wald intervals.
#' @param n_points Number of prediction points for a curve.
#' @param condition Named list of scalar values for interacting predictors.
#' @param by Name of a categorical interacting predictor; show one contrast
#'   block per observed level, relative to the same reference value.
#' @return A specification for the continuous argument of forest_model.
#' @examples
#' fit <- lm(mpg ~ splines::ns(wt, df = 3) + factor(am), data = mtcars)
#' forest_model(fit, continuous = list(
#'   wt = forest_continuous(at = 2:5, reference = 3)
#' ))
#' forest_model(fit, continuous = list(
#'   wt = forest_continuous(at = 2:5, reference = 3, display = "curve")
#' ))
#' @export
forest_continuous <- function(at = NULL, reference = NULL,
                              display = c("contrasts", "curve"),
                              label = NULL, conf.level = 0.95, n_points = 101L,
                              condition = NULL, by = NULL) {
  display <- match.arg(display)
  numeric_values <- function(x) is.numeric(x) && length(x) > 0L && all(is.finite(x))
  if (!is.null(at) && !numeric_values(at)) stop("at must contain finite numeric values")
  if (!is.null(reference) && (!numeric_values(reference) || length(reference) != 1L)) {
    stop("reference must be a single finite numeric value")
  }
  if (!is.null(label) && (!is.character(label) || length(label) != 1L || is.na(label))) {
    stop("label must be a single string")
  }
  if (!numeric_values(conf.level) || length(conf.level) != 1L || conf.level <= 0 || conf.level >= 1) {
    stop("conf.level must be between zero and one")
  }
  if (!numeric_values(n_points) || length(n_points) != 1L || n_points < 2 || n_points != floor(n_points)) {
    stop("n_points must be an integer of at least two")
  }
  if (!is.null(condition) && (!is.list(condition) || is.null(names(condition)) ||
      anyNA(names(condition)) || any(!nzchar(names(condition))) || anyDuplicated(names(condition)) ||
      any(!vapply(condition, function(x) is.atomic(x) && length(x) == 1L && !is.na(x), logical(1))))) {
    stop("condition must be a named list of non-missing scalar values")
  }
  if (!is.null(by) && (!is.character(by) || length(by) != 1L || is.na(by) || !nzchar(by))) {
    stop("by must name a single categorical interacting predictor")
  }
  if (!is.null(by) && by %in% names(condition)) stop("by cannot also appear in condition")
  structure(list(at = at, reference = reference, display = display, label = label,
                 conf.level = conf.level, n_points = n_points, condition = condition, by = by), class = "forest_continuous")
}

# Recover raw fitting data, not the transformed matrix stored in model.frame.
# Match the actual analysis rows (including subset and na.action). The model
# frame itself is sufficient when all RHS variables are present as raw columns.
continuous_model_data <- function(model, data = NULL) {
  mf <- stats::model.frame(model)
  vars <- all.vars(stats::delete.response(stats::terms(model)))
  if (is.null(data) && all(vars %in% names(mf))) return(mf)
  if (is.null(data)) {
    data <- tryCatch(eval(model$call$data, environment(stats::formula(model))),
                     error = function(e) NULL)
  }
  if (!is.data.frame(data) || !all(vars %in% names(data))) {
    stop("Original predictor data unavailable; supply continuous_data")
  }
  idx <- match(rownames(mf), rownames(data))
  if (anyNA(idx)) stop("continuous_data must contain the original fitting rows with matching row names")
  data[idx, , drop = FALSE]
}

# Use the stored terms/predvars to preserve orthogonal polynomials and spline
# knots. coxph has its own design-matrix convention (no intercept).
continuous_design <- function(model, data) {
  tt <- stats::delete.response(stats::terms(model))
  mf <- stats::model.frame(tt, data, na.action = stats::na.fail, xlev = model$xlevels)
  if (inherits(model, "coxph")) {
    stats::model.matrix(model, data = mf)
  } else {
    stats::model.matrix(tt, mf, contrasts.arg = model$contrasts)
  }
}

continuous_effect_rows <- function(model, variable, spec, data, vcov_matrix = NULL) {
  if (inherits(spec, "forest_continuous") && !is.null(spec$by)) {
    values <- data[[spec$by]]
    if (!is.factor(values) && !is.character(values) && !is.logical(values)) {
      stop("by must identify an observed categorical predictor")
    }
    levels <- if (is.factor(values)) levels(droplevels(values)) else sort(unique(values))
    by <- spec$by
    spec$by <- NULL
    parts <- lapply(levels, function(value) {
      one <- spec
      one$condition <- c(spec$condition, stats::setNames(list(value), by))
      continuous_effect_rows(model, variable, one, data, vcov_matrix)
    })
    return(list(rows = dplyr::bind_rows(lapply(parts, function(x) x$rows)),
                terms = unique(unlist(lapply(parts, function(x) x$terms)))))
  }
  if (!inherits(spec, "forest_continuous")) stop("Use forest_continuous() for each specification")
  if (!inherits(model, c("lm", "glm", "coxph")) || inherits(model, c("gam", "rms", "mlm", "coxphms", "coxph.penal"))) {
    stop("Continuous effects currently support ordinary lm, glm and coxph models")
  }
  tt <- stats::terms(model)
  labels <- attr(tt, "term.labels")
  term_vars <- lapply(labels, function(x) all.vars(str2lang_compat(x)))
  matched <- which(vapply(term_vars, function(x) variable %in% x, logical(1)))
  if (!length(matched)) stop("No model term found for continuous variable ", variable)
  modifiers <- setdiff(unique(unlist(term_vars[matched])), variable)
  if (!all(modifiers %in% names(spec$condition))) {
    stop("Interactions involving ", variable, " require explicit condition or by values: ",
         paste(setdiff(modifiers, names(spec$condition)), collapse = ", "))
  }
  if (!all(names(spec$condition) %in% modifiers)) stop("condition must name interacting predictors only")
  condition_data <- function(new) {
    for (nm in names(spec$condition)) {
      val <- spec$condition[[nm]]
      old <- data[[nm]]
      if (is.factor(old)) {
        if (!as.character(val) %in% levels(old)) stop("Unknown condition level for ", nm)
        new[[nm]] <- factor(rep(as.character(val), nrow(new)), levels = levels(old), ordered = is.ordered(old))
      } else {
        if (is.character(old) && !val %in% old) stop("Unknown condition level for ", nm)
        if (is.numeric(old) && (!is.numeric(val) || !is.finite(val))) stop("Numeric condition required for ", nm)
        if (is.logical(old) && !is.logical(val)) stop("Logical condition required for ", nm)
        new[[nm]] <- rep(val, nrow(new))
      }
    }
    new
  }
  if (length(attr(tt, "offset")) || !is.null(model$offset) ||
      any(grepl("(^|::)(strata|tt|frailty|pspline|ridge|cluster)\\(", labels))) {
    stop("Continuous effects do not currently support offsets or special Cox terms")
  }
  observed <- data[[variable]]
  if (!is.numeric(observed) || !is.null(dim(observed)) || any(!is.finite(observed))) {
    stop("Continuous variable must be a finite numeric vector: ", variable)
  }
  bounds <- range(observed)
  if (diff(bounds) <= 0) stop("Continuous variable has no variation: ", variable)
  ref <- if (is.null(spec$reference)) stats::median(observed) else spec$reference
  ticks <- if (is.null(spec$at)) seq(bounds[1], bounds[2], length.out = 5L) else sort(unique(spec$at))
  if (any(c(ticks, ref) < bounds[1] | c(ticks, ref) > bounds[2])) {
    warning("Continuous contrasts extrapolate beyond observed values of ", variable, call. = FALSE)
  }
  if (spec$display == "curve") {
    if (length(ticks) < 2L || max(abs(diff(ticks) - diff(ticks)[1])) > 1e-8 * max(1, diff(range(ticks)))) {
      stop("Curve tick values must be equally spaced and contain at least two values")
    }
    if (ref < min(ticks) || ref > max(ticks)) stop("Curve reference must fall within the tick range")
    at <- sort(unique(c(seq(min(ticks), max(ticks), length.out = spec$n_points), ref)))
  } else {
    at <- sort(unique(c(ticks, ref)))
  }
  # Check recovered data against the fitted design. This also prevents silently
  # using a mutated data object and verifies column alignment by name.
  beta <- stats::coef(model)
  if (is.null(names(beta)) || any(!is.finite(beta))) stop("Continuous effects require finite, non-aliased coefficients")
  fit_x <- stats::model.matrix(model)
  recovered_x <- continuous_design(model, data)
  if (!all(names(beta) %in% colnames(recovered_x)) || !all(names(beta) %in% colnames(fit_x)) ||
      !isTRUE(all.equal(unname(fit_x[, names(beta), drop = FALSE]),
                        unname(recovered_x[, names(beta), drop = FALSE]), check.attributes = FALSE))) {
    stop("continuous_data does not reproduce the fitted design matrix")
  }
  V <- if (is.null(vcov_matrix)) stats::vcov(model) else vcov_matrix
  if (!is.matrix(V) || is.null(rownames(V)) || is.null(colnames(V)) ||
      !all(names(beta) %in% rownames(V)) || !all(names(beta) %in% colnames(V))) {
    stop("continuous_vcov must be a named coefficient covariance matrix")
  }
  V <- V[names(beta), names(beta), drop = FALSE]
  if (any(!is.finite(V)) || !isSymmetric(unname(V), tol = 1e-8)) stop("Invalid coefficient covariance matrix")
  new <- data[rep(1L, length(at) + 1L), , drop = FALSE]
  new[[variable]] <- c(at, ref)
  X <- continuous_design(model, condition_data(new))[, names(beta), drop = FALSE]
  D <- sweep(X[seq_along(at), , drop = FALSE], 2, X[nrow(X), ], "-")
  estimate <- unname(drop(D %*% beta))
  variance <- rowSums((D %*% V) * D)
  if (any(!is.finite(variance)) || any(variance < -1e-10)) stop("Invalid contrast variance")
  se <- unname(sqrt(pmax(variance, 0)))
  use_t <- inherits(model, "lm") && !inherits(model, "glm") && is.null(vcov_matrix)
  crit <- if (use_t) stats::qt((1 + spec$conf.level) / 2, stats::df.residual(model)) else stats::qnorm((1 + spec$conf.level) / 2)
  p <- if (use_t) 2 * stats::pt(-abs(estimate / se), stats::df.residual(model)) else 2 * stats::pnorm(-abs(estimate / se))
  p[se == 0] <- NA_real_
  # Joint Wald test of all of the predictor's design columns. Do not infer a
  # nonlinearity test from arbitrary spline basis coefficient names.
  assigned <- attr(fit_x, "assign")
  cols <- intersect(colnames(fit_x)[assigned %in% matched], names(beta))
  p_global <- NA_real_
  if (length(modifiers)) {
    # Joint conditional Wald test over a dense grid of the observed predictor
    # range. Independent design contrasts avoid arbitrary basis coefficients.
    grid <- data[rep(1L, 102L), , drop = FALSE]
    grid[[variable]] <- c(seq(bounds[1], bounds[2], length.out = 101L), ref)
    Z <- continuous_design(model, condition_data(grid))[, names(beta), drop = FALSE]
    G <- sweep(Z[-nrow(Z), , drop = FALSE], 2, Z[nrow(Z), ], "-")
    q <- qr(t(G))
    rank <- q$rank
    if (rank > 0L) {
      G <- G[q$pivot[seq_len(rank)], , drop = FALSE]
      b <- drop(G %*% beta)
      S <- G %*% V %*% t(G)
    }
  } else {
    rank <- length(cols)
    if (rank > 0L) {
      b <- beta[cols]
      S <- V[cols, cols, drop = FALSE]
    }
  }
  if (rank > 0L) {
    W <- tryCatch(drop(crossprod(b, solve(S, b))), error = function(e) NA_real_)
    if (is.finite(W) && W >= 0) {
      p_global <- if (use_t) stats::pf(W / rank, rank, stats::df.residual(model), lower.tail = FALSE) else stats::pchisq(W, rank, lower.tail = FALSE)
    }
  }
  result <- tibble::tibble(continuous_value = at, estimate = estimate, std.error = se,
                           conf.low = estimate - crit * se, conf.high = estimate + crit * se,
                           p.value = p, reference = at == ref)
  label <- spec$label %||% attr(observed, "label", exact = TRUE) %||% variable
  if (length(spec$condition)) {
    conditioning <- paste(paste(names(spec$condition), unlist(spec$condition), sep = "="), collapse = ", ")
    label <- paste0(label, " (", conditioning, ")")
  }
  # An explicit header permits term-level statistics without pretending that
  # the contrast rows represent disjoint patient groups.
  heading <- tibble::tibble(variable = label, n = length(observed), p.global = p_global,
                            row_type = "continuous_heading", reference = FALSE)
  if (spec$display == "curve") {
    heading$level <- paste0("Ref: ", format(ref, trim = TRUE))
    out <- tibble::tibble(level = format(ticks, trim = TRUE), continuous_value = ticks,
                          reference = FALSE, row_type = "curve_tick")
    out$.curve <- vector("list", length(ticks))
    out$.curve[[1L]] <- result
  } else {
    out <- result
    out$level <- format(at, trim = TRUE)
    out$row_type <- "continuous_contrast"
  }
  out <- dplyr::bind_rows(heading, out)
  out$term_label <- labels[matched[1L]]
  out$continuous_reference <- ref
  out$continuous_condition <- if (length(spec$condition)) conditioning else NA_character_
  list(rows = out, terms = labels[matched])
}

# parse() also works on the package's supported pre-R-3.6 versions.
str2lang_compat <- function(x) parse(text = x, keep.source = FALSE)[[1L]]
