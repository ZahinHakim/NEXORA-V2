# NEXORA V2 | Multivariate input checks and interpretation
# Original functions by Awatif. Shared by the Hotelling and MANOVA modules.
# Pure checks are separate from Shiny so they can be tested with ordinary R data.

mv_check <- function(ok, message) {
  if (!isTRUE(ok)) stop(message, call. = FALSE)
}

mv_probability <- function(x) {
  is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 0 && x <= 1
}

# Only offer grouping columns with repeated labels. Ignore missing and blank labels.
mv_group_choices <- function(df) {
  names(df)[vapply(df, function(x) {
    if (!(is.character(x) || is.factor(x) || is.logical(x))) return(FALSE)
    x <- as.character(x)
    x <- x[!is.na(x) & nzchar(trimws(x))]
    length(unique(x)) >= 2 && anyDuplicated(x) > 0
  }, logical(1))]
}

validate_mv_inputs <- function(df, num_vars, group_var = NULL, exact_levels = NULL,
                               method = if (is.null(group_var)) "one" else "manova",
                               groups = NULL, alpha = .05) {
  mv_check(is.data.frame(df) && nrow(df) > 0, "Upload a dataset or choose a demo in Upload & Summary.")
  mv_check(!anyDuplicated(names(df)), "Give each column a unique name.")
  mv_check(method %in% c("one", "two", "manova"), "Choose an analysis.")
  mv_check(mv_probability(alpha) && alpha > 0 && alpha < 1, "Enter a significance level between 0 and 1.")
  mv_check(is.character(num_vars) && length(num_vars) >= 2 && !anyDuplicated(num_vars),
           "Choose at least two different numerical outcomes.")
  mv_check(all(num_vars %in% names(df)), "The dataset changed. Select the outcomes again.")
  mv_check(all(vapply(df[num_vars], is.numeric, logical(1))), "Choose numerical outcomes only.")

  y <- as.matrix(df[num_vars])
  p <- ncol(y)
  keep <- rowSums(!is.finite(y)) == 0
  outside <- 0L
  if (method == "one") {
    mv_check(is.null(exact_levels), "Select a grouping variable for a group comparison.")
    g <- rep("Sample", nrow(df))
  } else {
    mv_check(length(group_var) == 1 && group_var %in% names(df) && !group_var %in% num_vars,
             "Choose a separate grouping column.")
    raw <- df[[group_var]]
    mv_check(is.character(raw) || is.factor(raw) || is.logical(raw),
             "Select a category. Convert numeric codes in Data Health Centre first.")
    g <- as.character(raw)
    labelled <- !is.na(g) & nzchar(trimws(g))
    if (method == "two") {
      mv_check(length(groups) == 2 && !anyDuplicated(groups) && all(groups %in% g[labelled]),
               "Choose two different groups with valid labels.")
      outside <- sum(labelled & !g %in% groups)
      labelled <- labelled & g %in% groups
      exact_levels <- 2L
    }
    keep <- keep & labelled
    counts <- table(g[keep])
    mv_check(length(counts) >= 2, "At least two groups must have complete observations.")
    mv_check(length(counts) == length(unique(g[labelled])),
             "A whole group would be lost to missing values. Review the selected outcomes.")
    if (!is.null(exact_levels)) {
      mv_check(length(counts) == exact_levels, paste("Select exactly", exact_levels, "groups."))
    }
    mv_check(all(counts >= 2), "Each group needs at least two complete observations.")
  }

  # Remove group means before checking rank. Between-group differences can hide
  # constant or dependent outcomes within groups.
  z <- y[keep, , drop = FALSE]
  g <- g[keep]
  n <- nrow(z)
  k <- length(unique(g))
  mv_check(n - max(k, 1L) >= p,
           paste("Too few complete observations. Use fewer outcomes or provide at least",
                 p + max(k, 1L), "usable rows for this comparison."))
  for (j in seq_len(p)) z[, j] <- z[, j] - ave(z[, j], g, FUN = mean)
  scales <- apply(z, 2, stats::sd)
  bad <- !is.finite(scales) | scales <= 0
  mv_check(!any(bad), paste("No usable variation within the sample or groups for",
                           paste(num_vars[bad], collapse = ", ")))
  mv_check(qr(sweep(z, 2, scales, "/"), tol = 1e-7)$rank == p,
           "Some outcomes are exact or near copies or combinations of others. Remove a redundant outcome.")
  invisible(list(n = n, p = p, k = k, outside = outside,
                 excluded = nrow(df) - n - outside))
}

# Convert temporary input problems into a single, readable message.
mv_review <- function(s) {
  tryCatch({
    method <- s$type
    if (!is.null(s$data)) {
      upper <- if (identical(method, "manova")) .999 else .10
      mv_check(mv_probability(s$alpha) && s$alpha >= .001 && s$alpha <= upper,
               paste("Enter a significance level from 0.001 to", upper))
    }
    info <- validate_mv_inputs(s$data, s$vars, s$group, method = method,
                               groups = c(s$g1, s$g2), alpha = s$alpha)
    if (method == "one") {
      mv_check(length(s$mu) == info$p && all(is.finite(s$mu)),
               "Enter a reference mean for every selected outcome.")
    }
    list(info = info)
  }, error = function(e) list(error = conditionMessage(e)))
}

mv_status <- function(review) {
  if (!is.null(review$error)) {
    return(shiny::div(class = "alert alert-warning", role = "status",
                      shiny::strong("Check your selections"), shiny::p(review$error)))
  }
  a <- review$info
  shiny::div(class = "nx-note", role = "status",
    shiny::strong("Input checks passed"),
    shiny::p(sprintf("%d usable rows · %d outcomes · %d incomplete or unlabelled rows excluded",
                     a$n, a$p, a$excluded)),
    if (a$outside > 0) shiny::p(sprintf("%d rows belong to other groups.", a$outside)),
    shiny::p("Review the study assumptions before interpreting the result."))
}

# Store only a completed run. Reset immediately on a data or setting change.
mv_bind_run <- function(input, output, settings, button, calculate) {
  review <- shiny::reactive(mv_review(settings()))
  output$readiness <- shiny::renderUI(mv_status(review()))
  saved <- shiny::reactiveVal(NULL)
  shiny::observeEvent(settings(), saved(NULL), ignoreNULL = FALSE, priority = 100)
  shiny::observeEvent(input[[button]], {
    saved(NULL)
    s <- settings()
    check <- review()
    if (!is.null(check$error)) {
      shiny::showNotification(check$error, type = "warning")
      return()
    }
    tryCatch({
      value <- calculate(s)
      saved(list(value = value, settings = s))
    }, error = function(e) {
      shiny::showNotification(conditionMessage(e), type = "error", duration = 9)
    })
  })
  shiny::reactive({
    z <- saved()
    shiny::req(!is.null(z), identical(z$settings, settings()))
    z$value
  })
}

mv_words <- function(method, reject, target = NULL) {
  question <- switch(method,
    one = "the combined population means differ from the reference values",
    two = paste("the combined population means differ between", target),
    manova = "at least one group differs from the others in the combined population means",
    "the population means differ")
  if (reject) paste0("The data provide evidence that ", question, ".")
  else paste0("The data provide insufficient evidence that ", question,
              ". This does not establish equality.")
}

build_mv_conclusion <- function(test_name, stat_name, stat_val, df_text, p_val, alpha,
                                method = "generic", target = NULL, f_value = NULL) {
  if (!mv_probability(p_val) || !mv_probability(alpha) || alpha <= 0 || alpha >= 1 ||
      !is.numeric(stat_val) || length(stat_val) != 1 || !is.finite(stat_val)) {
    return(shiny::div(class = "alert alert-warning", "No reliable decision is available. Check the data and rerun."))
  }
  reject <- p_val < alpha
  fmt <- function(x) format(x, digits = 6, trim = TRUE)
  p_text <- if (p_val < 1e-15 && alpha >= 1e-15) "p < 1e-15" else paste("p =", fmt(p_val))
  shiny::div(class = "nx-card nx-result", role = "status",
    shiny::div(class = "nx-muted", test_name),
    shiny::h3(if (reject) "Reject H₀" else "Fail to reject H₀"),
    shiny::p(mv_words(method, reject, target)),
    shiny::p(paste0(stat_name, " = ", fmt(stat_val),
      if (is.null(f_value)) paste0(" · df = ", df_text) else paste0(" · F(", df_text, ") = ", fmt(f_value)),
      " · ", p_text, " · α = ", fmt(alpha))),
    if (method == "manova") shiny::p("Pillai’s trace determines this decision. The other three criteria are shown for comparison."),
    shiny::p(class = "nx-muted", "The overall test alone cannot identify which outcomes or group pairs differ."))
}
