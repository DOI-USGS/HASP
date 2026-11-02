#' Check whether an object is of an expected type
#'
#' @param x Object to check.
#' @param type Expected type. One of "character", "integer", "numeric",
#'   "double", "logical", "factor", "Date", "POSIXct", or "difftime".
#'
#' @returns Invisibly `TRUE` if validation passes; otherwise throws a
#'   descriptive `cli` error.
#'
#' @keywords internal
#' @noRd
#'
is_expected_type <- function(x, type) {
  type_checkers <- list(
    character = function(x) is.character(x) || is.factor(x),
    integer = is.integer,
    numeric = is.numeric,
    double = is.double,
    logical = is.logical,
    factor = is.factor,
    Date = function(x) inherits(x, "Date"),
    POSIXct = function(x) inherits(x, "POSIXct"),
    difftime = function(x) inherits(x, "difftime")
  )
  stopifnot(
    "Invalid `type` passed to `HASP:::is_expected_type()." = type %in%
      names(type_checkers)
  )

  check_type <- type_checkers[[type]]
  check_type(x)
}

#' Validate that an object has an expected class
#'
#' @param x Object to check.
#' @param type Expected type (see `is_expected_type()`). If `NULL`, no check is
#'   done.
#' @param x_name Optional name of `x` to use in error messages. Defaults to
#'   `"x"`.
#'
#' @returns Invisibly `TRUE` if validation passes; otherwise throws a
#'   descriptive `cli` error.
#'
#' @keywords internal
#' @noRd
#'
has_expected_class <- function(x, type, x_name = NULL) {
  # Return early if type not specified
  if (is.null(type)) {
    return(invisible(TRUE))
  }

  if (is_expected_type(x, type)) {
    return(invisible(TRUE))
  }

  x_name <- if (is.null(x_name)) "x" else x_name
  cli::cli_abort(c(
    "{.arg {x_name}} must have be class {.cls {type}}.",
    "x" = "{.arg {x_name}} has a length {.cls {class(x)}}. "
  ))
}

#' Validate that an object has an expected length
#'
#' @param x Object to check.
#' @param length Expected length. If `NULL`, no check is done.
#' @param x_name Optional name of `x` to use in error messages. Defaults to
#'   `"x"`.
#'
#' @returns Invisibly `TRUE` if validation passes; otherwise throws a
#'   descriptive `cli` error.
#'
#' @keywords internal
#' @noRd
#'
has_expected_length <- function(x, length, x_name = NULL) {
  # Return early if length not specified
  if (is.null(length)) {
    return(invisible(TRUE))
  }

  # Ensure expected length
  act_len <- length(x)
  x_name <- if (is.null(x_name)) "x" else x_name

  if (!identical(act_len, as.integer(length))) {
    cli::cli_abort(c(
      "{.arg {x_name}} must have length {length}.",
      "x" = "{.arg {x_name}} has a length {act_len}."
    ))
  }

  invisible(TRUE)
}

#' Validate that a vector contains only allowed values
#'
#' @param x Vector to check.
#' @param values Vector of allowed values.
#' @param x_name Optional name of `x` to use in error messages. Defaults to
#'   `"x"`.
#'
#' @returns Invisibly `TRUE` if validation passes; otherwise throws a
#'   descriptive `cli` error.
#'
#' @keywords internal
#' @noRd
#'
has_only_expected_values <- function(x, values, x_name = NULL) {
  mismatches <- setdiff(x, values)
  x_name <- if (is.null(x_name)) "x" else x_name

  if (length(mismatches) == 0) {
    return(invisible(TRUE))
  }

  cli::cli_abort(c(
    "{.arg {x_name}} must contain only the following values:  {.field values}.",
    "x" = "It contains the following: {.field {mismatches}}."
  ))
}

#' Validate that a vector contains all required values
#'
#' @param x Vector to check.
#' @param values Vector of values that must all be present in `x`.
#' @param x_name Optional name of `x` to use in error messages. Defaults to
#'   `"x"`.
#'
#' @returns Invisibly `TRUE` if validation passes; otherwise throws a
#'   descriptive `cli` error.
#'
#' @keywords internal
#' @noRd
#'
has_all_values <- function(x, values, x_name = NULL) {
  missing_vals <- setdiff(values, x)

  if (length(missing_vals) == 0) {
    return(invisible(TRUE))
  }

  x_name <- if (is.null(x_name)) "x" else x_name
  cli::cli_abort(c(
    "{.arg {x_name}} must contain all of the following values:",
    " " = " {.field {values}}",
    "x" = "{.arg {x_name}} does not contain the following:",
    " " = " {.field {missing_vals}}"
  ))
}

#' Validate that a vector has an expected number of unique values
#'
#' @param x Vector to check.
#' @param n Expected number of unique values in `x`.
#' @param x_name Optional name of `x` to use in error messages. Defaults to `"x"`.
#'
#' @returns Invisibly `TRUE` if validation passes; otherwise throws a
#'   descriptive `cli` error.
#'
#' @keywords internal
#' @noRd
#'
has_n_unique_values <- function(x, n, x_name = NULL) {
  act_n <- dplyr::n_distinct(x)
  if (identical(act_n, as.integer(n))) {
    return(invisible(TRUE))
  }

  x_name <- if (is.null(x_name)) "x" else x_name
  cli::cli_abort(c(
    "{.arg {x_name}} must have {n} unique value{?s}.",
    "x" = "{.arg {x_name}} has a {act_n} unique value{?s}. "
  ))
}

#' Validate that a data frame has expected columns (and optionally types)
#'
#' @param data_frame A data frame.
#' @param col_specs Optional character vector. Unnamed elements are column names
#'   that must exist. Named elements (`col_name = "type"`) must also have the
#'   given type (see [is_expected_type()]). If `NULL`, only `data_frame` itself
#'   is checked.
#'
#' @returns Invisibly `TRUE` if validation passes; otherwise throws a
#'   descriptive `cli` error.
#'
#' @keywords internal
#' @noRd
#'
has_expected_columns <- function(data_frame, col_specs = NULL) {
  # Ensure data_frame is a data frame
  if (!is.data.frame(data_frame)) {
    cli::cli_abort(c(
      "{.arg data_frame} must be a data frame.",
      "x" = "{.arg data_frame} is class {.cls {class(data_frame)}}."
    ))
  }

  # If no columns specified, exit early
  if (is.null(col_specs)) {
    return(invisible(TRUE))
  }

  # Required column names: the name if given a type, else the value itself
  nms <- names(col_specs)
  if (is.null(nms)) {
    nms <- rep("", length(col_specs))
  }
  has_type <- nzchar(nms)
  col_names <- ifelse(has_type, nms, col_specs)

  # Error if required columns are not in data_frame
  missing_cols <- setdiff(col_names, names(data_frame))
  if (length(missing_cols) > 0) {
    cli::cli_abort(c(
      "{.arg data_frame} must have the following column{?s}: {.field {col_names}}.",
      "x" = "{.arg data_frame} is missing {length(missing_cols)} expected column{?s}:",
      " " = "{.field {missing_cols}}."
    ))
  }

  # Check column types
  cols_ext_types <- col_specs[has_type]

  if (length(cols_ext_types) == 0) {
    return(invisible(TRUE))
  }

  right_col_type <- mapply(
    is_expected_type,
    x = data_frame[names(cols_ext_types)],
    type = cols_ext_types
  )

  if (!all(right_col_type)) {
    wrong_col <- names(right_col_type)[!right_col_type]
    exp_class <- unname(cols_ext_types[wrong_col])
    actual_class <- vapply(data_frame[wrong_col], class, character(1))

    exp_bullets <- sprintf("• {.field %s} = {.cls %s}", wrong_col, exp_class) |>
      setNames(rep(" ", times = length(wrong_col)))

    act_bullets <- sprintf(
      "• {.field %s} = {.cls %s}",
      wrong_col,
      actual_class
    ) |>
      setNames(rep(" ", times = length(wrong_col)))

    cli::cli_abort(c(
      "{.arg data_frame} has {length(wrong_col)} column{?s} with incorrect type{?s}.",
      "x" = "{.arg data_frame} has the following:",
      exp_bullets,
      "i" = "{.arg data_frame} has the following:",
      act_bullets
    ))
  }

  invisible(TRUE)
}

#' Check whether a value can be coerced to a date-time
#'
#' @param p Value to check.
#' @param bounding If `TRUE`, `".."` (an open interval bound) is treated as
#'   valid.
#'
#' @returns Invisibly `TRUE` if validation passes; otherwise throws a
#'   descriptive `cli` error.
#'
#' @keywords internal
#' @noRd
#'
is_valid_datetime <- function(p, bounding = FALSE) {
  # Accept half-bounded ".."
  if (bounding && is.character(p) && identical(p, "..")) {
    return(TRUE)
  }

  # Try coercion; if warning/error, treat as invalid
  coerced <- try(as.POSIXct(p, tz = "UTC"), silent = TRUE)
  !inherits(coerced, "try-error") && length(coerced) == 1 && !is.na(coerced)
}

#' Validate a single time value, interval, or duration
#'
#' @param time Length-1 date-time object or character string: a date-time, a
#'   (half-)bounded interval such as "start/end" or "../end", or a duration such
#'   as "P1M".
#'
#' @returns Invisibly `TRUE` if validation passes; otherwise throws a
#'   descriptive `cli` error.
#'
#' @keywords internal
#' @noRd
is_valid_single_time <- function(time) {
  # Reusable error text
  error_bullets <- c(
    "{.arg time} must be coercible to a datetime or a character in the following format:",
    "*" = "A date-time: \"2018-02-12T23:20:50Z\"",
    "*" = "A bounded interval: \"2018-02-12T00:00:00Z/2018-03-18T12:31:12Z\"",
    "*" = "Half-bounded intervals: \"2018-02-12T00:00:00Z/..\" or \"../2018-03-18T12:31:12Z\"",
    "*" = "Duration objects: \"P1M\" for data from the past month or \"PT36H\" for the last 36 hours"
  )

  has_expected_length(time, length = 1, x_name = "time")

  if (!is.character(time)) {
    if (is_valid_datetime(time)) {
      return(invisible(TRUE))
    }

    cli::cli_abort(c(
      error_bullets,
      "x" = "{.arg time} is class {.cls {class(time)}} and not coercible to a date-time object."
    ))
  }

  # Can be coerced into duration?
  is_duration <- !is.na(suppressWarnings(lubridate::as.duration(time)))
  if (is_duration) {
    return(invisible(TRUE))
  }

  parts <- strsplit(time, "/", fixed = TRUE)[[1]]

  if (length(parts) == 0 || length(parts) > 2) {
    cli::cli_abort(c(
      error_bullets,
      "x" = "{.arg time} must have exactly one or two parts separated by a single \"/\"."
    ))
  }

  valid_pieces <- vapply(
    parts,
    is_valid_datetime,
    logical(1),
    bounding = TRUE
  )

  if (!all(valid_pieces)) {
    cli::cli_abort(c(
      error_bullets,
      "x" = "The following piece{?s} of {.arg time} {?is/are} invalid:
        {.code {parts[!valid_pieces]}}"
    ))
  }

  # Bounded intervals must be in chronological order
  if (length(parts) == 2 && !any(parts == "..")) {
    starts_before_end <- as.POSIXct(parts[1], tz = "UTC") <=
      as.POSIXct(parts[2], tz = "UTC")
    if (!starts_before_end) {
      cli::cli_abort(c(
        error_bullets,
        "x" = "The start of the interval in {.arg time} must not be after the end."
      ))
    }
  }

  invisible(TRUE)
}

#' Validate a time value of length one or two
#'
#' @param time Either a single value (see [is_valid_single_time()]) or two
#'   date-time values.
#'
#' @returns Invisibly `TRUE` if validation passes; otherwise throws a
#'   descriptive `cli` error.
#'
#' @keywords internal
#' @noRd
#'
is_valid_time <- function(time) {
  if (length(time) == 1) {
    return(is_valid_single_time(time))
  }

  if (length(time) > 2) {
    cli::cli_abort(c(
      "{.arg time} must not have a length greater than 2.",
      "x" = "{.arg time} has a length of {length(time)}."
    ))
  }

  # length 0 or 2
  has_expected_length(time, length = 2, x_name = "time")

  valid_pieces <- vapply(time, is_valid_datetime, logical(1))
  if (!all(valid_pieces)) {
    cli::cli_abort(c(
      "{.arg time} must contain two values coercible to date-times.",
      "x" = "At least one value of {.arg time} is not a valid date-time."
    ))
  }

  invisible(TRUE)
}
#' Validate monitoring location IDs
#'
#' @param monitoring_location_id Character vector of IDs in the form
#'   `"AGENCY-NUMBER"` (e.g. `"USGS-02238500"`).
#' @param length Expected length of `monitoring_location_id`. If `NULL`, length
#'   is not checked.
#'
#' @returns Invisibly `TRUE` if validation passes; otherwise throws a
#'   descriptive `cli` error.
#'
#' @keywords internal
#' @noRd
#'
is_valid_monitoring_location_id <- function(
  monitoring_location_id,
  length = NULL
) {
  # Ensure character
  has_expected_class(
    monitoring_location_id,
    "character",
    x_name = "monitoring_location_id"
  )

  # Ensure expected length
  has_expected_length(
    x = monitoring_location_id,
    length = length,
    x_name = "monitoring_location_id"
  )

  # Matches pattern: letters, hyphen, numbers
  matches_pattern <- grepl("[A-Za-z]+-[0-9]+", monitoring_location_id)

  if (any(!matches_pattern)) {
    cli::cli_abort(c(
      "{.arg monitoring_location_id} must have a valid syntax.",
      "x" = "The following {?is/are} invalid: {.code {monitoring_location_id[!matches_pattern]}}.",
      "i" = "Monitoring location IDs are created by combining the agency code of
      the agency responsible for the monitoring location (e.g. USGS) with the
      ID number of the monitoring location (e.g. 02238500), separated by a
      hyphen (e.g. USGS-02238500)."
    ))
  }

  invisible(TRUE)
}

#' Validate USGS parameter codes
#'
#' @param parameter_code Character vector of 5-character parameter codes found
#'   in `dataRetrieval::parameterCdFile`.
#' @param length Expected length of `parameter_code`. If `NULL`, length is not
#'   checked.
#'
#' @returns Invisibly `TRUE` if validation passes; otherwise throws a
#'   descriptive `cli` error.
#'
#' @keywords internal
#' @noRd
#'
is_valid_parameter_code <- function(parameter_code, length = NULL) {
  # Ensure character
  has_expected_class(parameter_code, "character", x_name = "parameter_code")

  # Ensure expected length
  has_expected_length(
    x = parameter_code,
    length = length,
    x_name = "parameter_code"
  )
  # Ensure 5 characters
  pcode_nchar <- nchar(parameter_code)
  pcode_nchar_valid <- vapply(
    pcode_nchar,
    FUN = \(x) identical(x, 5L),
    FUN.VALUE = logical(1)
  )

  if (!all(pcode_nchar_valid)) {
    cli::cli_abort(c(
      "{.arg parameter_code} must have 5 characters.",
      "x" = "The following {?is/are} invalid: {.code {parameter_code[!pcode_nchar_valid]}}."
    ))
  }

  # Ensure in parameterCdFile
  valid_pcode <- parameter_code %in%
    dataRetrieval::parameterCdFile[["parameter_cd"]]

  if (any(!valid_pcode)) {
    cli::cli_abort(c(
      "{.arg parameter_code} must be a valid parameter code.",
      "x" = "The following {?is/are} invalid: {.code {parameter_code[!valid_pcode]}}.",
      "i" = "To view valid parameter code, see {.help dataRetrieval::parameterCdFile}."
    ))
  }

  invisible(TRUE)
}
