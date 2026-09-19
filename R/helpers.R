`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0L) y else x
}

get_input <- function(input, id, default = NULL) {
  value <- input[[id]]
  if (is.null(value) || length(value) == 0L) default else value
}

clean_text <- function(x) {
  x <- as.character(x %||% "")
  x[is.na(x)] <- ""
  trimws(x)
}

nonempty <- function(x) {
  nzchar(clean_text(x))
}

safe_number <- function(x) {
  if (is.null(x) || length(x) == 0L) {
    return(NA_real_)
  }
  x <- x[[1]]
  if (is.na(x) || identical(x, "")) {
    return(NA_real_)
  }
  suppressWarnings(as.numeric(x))
}

safe_integer <- function(x) {
  value <- safe_number(x)
  if (is.na(value)) NA_integer_ else as.integer(value)
}

choice_label <- function(value, choices) {
  value <- clean_text(value)[1]
  match_index <- match(value, unname(choices))
  if (is.na(match_index)) value else names(choices)[match_index]
}

collapse_values <- function(x, separator = " | ") {
  x <- clean_text(x)
  x <- x[nzchar(x)]
  if (length(x) == 0L) "" else paste(x, collapse = separator)
}

safe_file_stem <- function(x, fallback = "session") {
  x <- clean_text(x)[1]
  x <- gsub("[^A-Za-z0-9_-]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  if (!nzchar(x)) fallback else substr(x, 1L, 80L)
}

duration_to_months <- function(value, unit, type = "numeric") {
  type <- clean_text(type)[1]
  if (identical(type, "permanent")) {
    return(Inf)
  }
  if (!identical(type, "numeric")) {
    return(NA_real_)
  }

  value <- safe_number(value)
  unit <- clean_text(unit)[1]
  if (is.na(value) || value < 0) {
    return(NA_real_)
  }

  multiplier <- switch(
    unit,
    weeks = 12 / 52,
    months = 1,
    years = 12,
    NA_real_
  )

  value * multiplier
}

validate_probability_triplet <- function(p5, p50, p95) {
  values <- c(p5 = safe_number(p5), p50 = safe_number(p50), p95 = safe_number(p95))

  if (all(is.na(values))) {
    return(list(status = "missing", message = "No estimates entered.", values = values))
  }
  if (any(is.na(values))) {
    return(list(
      status = "incomplete",
      message = "Enter all three percentiles or leave all three blank.",
      values = values
    ))
  }
  if (any(values < 0 | values > 100)) {
    return(list(
      status = "invalid",
      message = "Each estimate must be between 0 and 100 percent.",
      values = values
    ))
  }
  if (!(values[["p5"]] <= values[["p50"]] && values[["p50"]] <= values[["p95"]])) {
    return(list(
      status = "invalid",
      message = "Please review: P5 must be no greater than P50, and P50 no greater than P95.",
      values = values
    ))
  }

  list(status = "valid", message = "Percentile order is coherent.", values = values)
}

validate_duration_triplet <- function(triplet) {
  required_names <- c("p5", "p50", "p95")
  if (!all(required_names %in% names(triplet))) {
    stop("Duration triplet must contain p5, p50, and p95.", call. = FALSE)
  }
  invalid <- vapply(required_names, function(q) {
    item <- triplet[[q]]
    value <- safe_number(item$value)
    identical(item$type, "numeric") && !is.na(value) &&
      (!is.finite(value) || value < 0 || !item$unit %in% c("weeks", "months", "years"))
  }, logical(1))
  if (any(invalid)) return(list(status = "invalid", message = "Numeric durations must be finite and nonnegative, with a valid unit.",
                                months = stats::setNames(rep(NA_real_, 3L), required_names)))

  normalized <- vapply(
    required_names,
    function(percentile) {
      item <- triplet[[percentile]]
      duration_to_months(item$value, item$unit, item$type)
    },
    numeric(1)
  )

  types <- vapply(
    required_names,
    function(percentile) clean_text(triplet[[percentile]]$type)[1],
    character(1)
  )

  if (all(!nzchar(types))) {
    return(list(status = "missing", message = "No duration estimates entered.", months = normalized))
  }
  if (all(types == "unable")) {
    return(list(
      status = "valid",
      message = "Unable to judge has been recorded for all three duration percentiles.",
      months = normalized
    ))
  }
  if (any(types == "unable" | !nzchar(types)) || any(is.na(normalized))) {
    return(list(
      status = "incomplete",
      message = "Complete all three duration percentiles or mark all three unable to judge.",
      months = normalized
    ))
  }
  if (!(normalized[["p5"]] <= normalized[["p50"]] && normalized[["p50"]] <= normalized[["p95"]])) {
    return(list(
      status = "invalid",
      message = "Please review: duration P5 must be no greater than P50, and P50 no greater than P95.",
      months = normalized
    ))
  }

  list(status = "valid", message = "Duration percentile order is coherent.", months = normalized)
}

empty_data_frame <- function(columns) {
  result <- as.data.frame(
    setNames(replicate(length(columns), character(0), simplify = FALSE), columns),
    stringsAsFactors = FALSE
  )
  result
}

bind_rows_base <- function(rows, columns) {
  if (length(rows) == 0L) {
    return(empty_data_frame(columns))
  }

  normalized <- lapply(rows, function(row) {
    missing_columns <- setdiff(columns, names(row))
    for (column in missing_columns) {
      row[[column]] <- NA_character_
    }
    row <- row[columns]
    as.data.frame(row, stringsAsFactors = FALSE, optional = TRUE)
  })

  result <- do.call(rbind, normalized)
  rownames(result) <- NULL
  result
}

format_utc <- function(time = Sys.time()) {
  format(time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC", usetz = FALSE)
}
