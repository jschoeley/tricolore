# Input validation for Tricolore() and TricoloreSextant(). Errors are
# reported as coming from the calling user-facing function.

ValidateMainArguments <- function(df, p1, p2, p3, call = rlang::caller_env()) {
  rlang::check_required(df, call = call)
  rlang::check_required(p1, call = call)
  rlang::check_required(p2, call = call)
  rlang::check_required(p3, call = call)

  if (!is.data.frame(df)) {
    cli::cli_abort(
      "{.arg df} must be a data frame, not {.obj_type_friendly {df}}.",
      call = call
    )
  }

  vars <- list(p1 = p1, p2 = p2, p3 = p3)
  for (arg in names(vars)) {
    var <- vars[[arg]]
    if (!rlang::is_string(var)) {
      cli::cli_abort(
        "{.arg {arg}} must be a single string, not {.obj_type_friendly {var}}.",
        call = call
      )
    }
    if (!var %in% names(df)) {
      cli::cli_abort(
        "Can't find variable {.val {var}} ({.arg {arg}}) in {.arg df}.",
        call = call
      )
    }
    if (!is.numeric(df[[var]])) {
      cli::cli_abort(
        c(
          "Variable {.val {var}} ({.arg {arg}}) must be numeric.",
          x = "It is {.obj_type_friendly {df[[var]]}}."
        ),
        call = call
      )
    }
    # NA, Inf, NaN are allowed and return NA as color
    if (any(df[[var]] < 0, na.rm = TRUE)) {
      cli::cli_abort(
        "Variable {.val {var}} ({.arg {arg}}) must not contain negative values.",
        call = call
      )
    }
  }

  invisible()
}

ValidateParametersShared <- function(pars, call = rlang::caller_env()) {
  center <- pars$center
  center_ok <- (length(center) == 1 && is.na(center)) ||
    (is.numeric(center) && length(center) == 3 && !anyNA(center) &&
      isTRUE(all.equal(sum(center), 1)) && all(center > 0))
  if (!center_ok) {
    cli::cli_abort(
      paste(
        "{.arg center} must be {.code NA} or a numeric vector of three",
        "positive values summing to 1."
      ),
      call = call
    )
  }

  for (arg in c("legend", "show_data", "show_center", "crop")) {
    if (!rlang::is_bool(pars[[arg]])) {
      cli::cli_abort(
        "{.arg {arg}} must be {.code TRUE} or {.code FALSE}.",
        call = call
      )
    }
  }

  if (!rlang::is_string(pars$label_as, c("pct", "pct_diff"))) {
    cli::cli_abort(
      "{.arg label_as} must be {.val pct} or {.val pct_diff}.",
      call = call
    )
  }

  invisible()
}

ValidateParametersTricolore <- function(pars, call = rlang::caller_env()) {
  breaks <- pars$breaks
  breaks_ok <- is.numeric(breaks) && length(breaks) == 1 && !is.na(breaks) &&
    breaks > 1 && (is.infinite(breaks) || breaks == trunc(breaks))
  if (!breaks_ok) {
    cli::cli_abort(
      "{.arg breaks} must be a whole number greater than 1, or {.code Inf}.",
      call = call
    )
  }

  for (arg in c("hue", "chroma", "lightness", "contrast")) {
    value <- pars[[arg]]
    if (!is_number(value) || value < 0 || value > 1) {
      cli::cli_abort(
        "{.arg {arg}} must be a number between 0 and 1.",
        call = call
      )
    }
  }

  if (!is_number(pars$spread) || pars$spread <= 0) {
    cli::cli_abort("{.arg spread} must be a positive number.", call = call)
  }

  ValidateParametersShared(pars, call = call)
}

ValidateParametersTricoloreSextant <- function(pars, call = rlang::caller_env()) {
  if (!is.character(pars$values) || length(pars$values) != 6) {
    cli::cli_abort(
      "{.arg values} must be a character vector of 6 colors.",
      call = call
    )
  }

  ValidateParametersShared(pars, call = call)
}

is_number <- function(x) {
  is.numeric(x) && length(x) == 1 && is.finite(x)
}
