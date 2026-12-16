# Extract rows using the fitted design matrix's coefficient-to-term assignment.
# Only call a factor level a reference when the actual coding proves it.
model_forest_terms <- function(model, factor_separate_line, n_logical_true_only) {
  mf <- stats::model.frame(model)
  tt <- stats::terms(model)
  labels <- attr(tt, "term.labels")
  X <- stats::model.matrix(model)
  assignments <- attr(X, "assign")
  if (is.null(assignments) || length(assignments) != ncol(X)) {
    stop("Cannot identify coefficient-to-term mapping for this model")
  }
  tidy <- tryCatch(broom::tidy(model, conf.int = TRUE), error = function(e) {
    warning("Model confidence intervals could not be calculated; using Wald intervals: ",
            conditionMessage(e), call. = FALSE)
    out <- broom::tidy(model)
    critical <- if (inherits(model, "lm") && !inherits(model, "glm")) {
      stats::qt(.975, stats::df.residual(model))
    } else stats::qnorm(.975)
    out$conf.low <- out$estimate - critical * out$std.error
    out$conf.high <- out$estimate + critical * out$std.error
    out
  })
  if (!all(c("estimate", "conf.low", "conf.high", "p.value") %in% names(tidy))) {
    stop("Model does not provide coefficient estimates, confidence intervals and p-values")
  }

  # Some model methods strip labels from factors. Recover labels from the
  # original data only when the fitting rows and observed values agree.
  source <- tryCatch(eval(model$call$data, environment(stats::formula(model))),
                     error = function(e) NULL)
  source_index <- if (is.data.frame(source)) match(rownames(mf), rownames(source)) else NULL
  display_label <- function(name, fallback = name) {
    if (!name %in% names(mf)) return(fallback)
    value <- mf[[name]]
    lab <- attr(value, "label", exact = TRUE)
    if (is.null(lab) && !is.null(source_index) && !anyNA(source_index) && name %in% names(source) &&
        isTRUE(all.equal(as.character(value), as.character(source[[name]][source_index])))) {
      lab <- attr(source[[name]], "label", exact = TRUE)
    }
    if (is.character(lab) && length(lab) == 1L && !is.na(lab)) lab else fallback
  }
  event_time <- event_status <- rep(NA_real_, nrow(mf))
  if (inherits(model, "coxph")) {
    y <- stats::model.response(mf)
    if (inherits(y, "Surv")) {
      type <- attr(y, "type")
      if (identical(type, "right")) {
        event_time <- y[, "time"]; event_status <- y[, "status"]
      } else if (identical(type, "counting")) {
        event_time <- y[, "stop"] - y[, "start"]; event_status <- y[, "status"]
      }
    }
  }
  counts <- function(index) {
    ans <- list(n = sum(index), total = nrow(mf))
    if (inherits(model, "coxph")) {
      ans$person_time <- if (anyNA(event_time)) NA_real_ else sum(event_time[index])
      ans$n_events <- if (anyNA(event_status)) NA_real_ else sum(event_status[index])
    }
    tibble::as_tibble(ans)
  }
  rows <- lapply(seq_along(labels), function(i) {
    label <- labels[i]
    cols <- which(assignments == i & colnames(X) %in% tidy$term)
    if (!length(cols)) return(NULL)
    parsed <- parse(text = label, keep.source = FALSE)[[1L]]
    name <- if (is.symbol(parsed)) as.character(parsed) else label
    if (!name %in% names(mf) && label %in% names(mf)) name <- label
    value <- mf[[name]]
    lab <- display_label(name, name)
    clazz <- if (is.null(value)) NA_character_ else if (is.matrix(value)) "matrix" else class(value)[1L]
    # Map treatment-coded factor levels via actual matrix rows, even if the
    # reference level is not the first. Non-treatment coding stays as raw
    # coefficients (no invented reference level or subgroup count).
    if ((is.factor(value) || is.character(value)) && attr(tt, "order")[i] == 1L) {
      lev <- if (is.factor(value)) levels(droplevels(value)) else sort(unique(value))
      pattern <- lapply(lev, function(v) unique(X[which(as.character(value) == v), cols, drop = FALSE]))
      if (length(lev) == length(cols) + 1L && all(vapply(pattern, nrow, integer(1)) == 1L)) {
        M <- do.call(rbind, pattern)
        if (all(M %in% c(0, 1)) && sum(rowSums(M) == 0) == 1L &&
            all(rowSums(M) <= 1) && all(colSums(M) == 1)) {
          ref <- which(rowSums(M) == 0)
          order_levels <- c(ref, setdiff(seq_along(lev), ref))
          out <- dplyr::bind_rows(lapply(seq_along(order_levels), function(k) {
            j <- order_levels[k]
            term <- if (j == ref) NA_character_ else colnames(X)[cols[which(M[j, ] == 1)]]
            dplyr::bind_cols(tibble::tibble(term_label = label,
                variable = if (!factor_separate_line && k == 1L) lab else NA_character_,
                class = clazz, level = lev[j], level_no = k, term = term,
                reference = j == ref), counts(as.character(value) == lev[j]))
          }))
          if (factor_separate_line) {
            out <- dplyr::bind_rows(tibble::tibble(term_label = label, variable = lab,
                         class = clazz, reference = FALSE), out)
          }
          return(out)
        }
      }
    }
    # One coefficient or a multi-column term (interactions, polynomial basis,
    # non-treatment factor contrasts). Keep all coefficients in model order.
    out <- tibble::tibble(term_label = label, variable = c(lab, rep(NA_character_, length(cols) - 1L)),
        class = clazz, term = colnames(X)[cols], level_no = NA_integer_, reference = FALSE,
        level = if (length(cols) > 1L || attr(tt, "order")[i] > 1L ||
                    is.factor(value) || is.character(value)) colnames(X)[cols] else NA_character_)
    if (attr(tt, "order")[i] == 1L && !is.factor(value) && !is.character(value)) {
      index <- if (is.logical(value) && n_logical_true_only) !is.na(value) & value else rep(TRUE, nrow(mf))
      out <- dplyr::bind_cols(out, counts(index))
    }
    out
  })
  out <- dplyr::bind_rows(rows)
  if (!nrow(out)) stop("No plottable coefficients found")
  # Preserve any fitted coefficients not exposed via the ordinary design
  # assignment, instead of silently omitting them.
  extra <- setdiff(intersect(names(stats::coef(model)), tidy$term), c("(Intercept)", out$term))
  if (length(extra)) {
    warning("Displaying coefficients without term mapping: ", paste(extra, collapse = ", "), call. = FALSE)
    out <- dplyr::bind_rows(out, tibble::tibble(term_label = extra, variable = extra,
        term = extra, reference = FALSE))
  }
  for (field in c("n", "total", "level_no")) if (!field %in% names(out)) out[[field]] <- NA_integer_
  if (inherits(model, "coxph")) {
    for (field in c("person_time", "n_events")) if (!field %in% names(out)) out[[field]] <- NA_real_
  }
  out <- dplyr::left_join(out, tidy, by = "term")
  out$estimate[out$reference] <- 0
  out
}
