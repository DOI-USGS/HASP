# Helper: expects `expr` to return TRUE invisibly
expect_invisible_true <- function(expr) {
  res <- withVisible(expr)
  testthat::expect_false(res$visible)
  testthat::expect_true(res$value)
}

# is_expected_type() ------------------------------------------------------

test_that("is_expected_type() returns TRUE for matching types", {
  expect_true(is_expected_type("a", "character"))
  expect_true(is_expected_type(factor("a"), "character"))
  expect_true(is_expected_type(1L, "integer"))
  expect_true(is_expected_type(1L, "numeric"))
  expect_true(is_expected_type(1.5, "numeric"))
  expect_true(is_expected_type(1.5, "double"))
  expect_true(is_expected_type(TRUE, "logical"))
  expect_true(is_expected_type(factor("a"), "factor"))
  expect_true(is_expected_type(Sys.Date(), "Date"))
  expect_true(is_expected_type(Sys.time(), "POSIXct"))
  expect_true(is_expected_type(as.difftime(1, units = "days"), "difftime"))
})

test_that("is_expected_type() returns FALSE for mismatched types", {
  expect_false(is_expected_type(1, "character"))
  expect_false(is_expected_type(1.5, "integer"))
  expect_false(is_expected_type("a", "numeric"))
  expect_false(is_expected_type(1L, "double"))
  expect_false(is_expected_type(1, "logical"))
  expect_false(is_expected_type("a", "factor"))
  expect_false(is_expected_type("2020-01-01", "Date"))
  expect_false(is_expected_type(Sys.Date(), "POSIXct"))
  expect_false(is_expected_type(1, "difftime"))
})

test_that("is_expected_type() errors on an unsupported type", {
  expect_error(is_expected_type(1, "not_a_type"), "Invalid `type`")
})

# has_expected_class() ----------------------------------------------------

test_that("has_expected_class() invisibly returns TRUE when valid", {
  expect_invisible_true(has_expected_class("a", "character"))
  expect_invisible_true(has_expected_class(1L, "integer"))
  expect_invisible_true(has_expected_class(Sys.Date(), "Date", x_name = "d"))
})

test_that("has_expected_class() invisibly returns TRUE when type is NULL", {
  expect_invisible_true(has_expected_class(1, NULL))
  expect_invisible_true(has_expected_class(list(), NULL))
})

test_that("has_expected_class() errors when class is wrong", {
  expect_error(has_expected_class(1, "character"), "must have class")
  expect_error(has_expected_class("a", "numeric", x_name = "my_var"), "my_var")
  expect_error(has_expected_class(TRUE, "Date"))
})

test_that("has_expected_class() errors on an unsupported type", {
  expect_error(has_expected_class(1, "not_a_type"), "Invalid `type`")
})

# has_expected_length() ---------------------------------------------------

test_that("has_expected_length() invisibly returns TRUE when valid", {
  expect_invisible_true(has_expected_length(1:3, 3))
  expect_invisible_true(has_expected_length("a", 1L))
  expect_invisible_true(has_expected_length(character(0), 0))
  expect_invisible_true(has_expected_length(list(1, 2), 2, x_name = "lst"))
})

test_that("has_expected_length() invisibly returns TRUE when length is NULL", {
  expect_invisible_true(has_expected_length(1:10, NULL))
})

test_that("has_expected_length() errors when length is wrong", {
  expect_error(has_expected_length(1:3, 2), "must have length 2")
  expect_error(has_expected_length(NULL, 1), "must have length 1")
  expect_error(
    has_expected_length(1:3, 1, x_name = "my_var"),
    "`my_var` must have length 1"
  )
})

# has_only_expected_values() ----------------------------------------------

test_that("has_only_expected_values() invisibly returns TRUE when valid", {
  expect_invisible_true(has_only_expected_values(c("a", "b"), c("a", "b", "c")))
  expect_invisible_true(has_only_expected_values(c("a", "a"), "a"))
  expect_invisible_true(has_only_expected_values(character(0), c("a", "b")))
  expect_invisible_true(has_only_expected_values(1:3, 1:5, x_name = "nums"))
})

test_that("has_only_expected_values() errors on unexpected values", {
  expect_error(
    has_only_expected_values(c("a", "z"), c("a", "b")),
    "must contain only the following values:"
  )
  expect_error(
    has_only_expected_values(c("a", "z"), c("a", "b"), x_name = "my_var"),
    "`my_var` must contain only the following values:"
  )
  expect_error(has_only_expected_values(1:3, 1:2))
})

# has_all_values() --------------------------------------------------------

test_that("has_all_values() invisibly returns TRUE when valid", {
  expect_invisible_true(has_all_values(c("a", "b", "c"), c("a", "b")))
  expect_invisible_true(has_all_values(c("a", "b"), c("a", "b")))
  expect_invisible_true(has_all_values(1:5, integer(0)))
  expect_invisible_true(has_all_values(1:5, 2:3, x_name = "nums"))
})

test_that("has_all_values() errors when values are missing", {
  expect_error(
    has_all_values(c("a", "b"), c("a", "b", "c")),
    "must contain all of the following values"
  )
  expect_error(has_all_values(character(0), "a"))
  expect_error(has_all_values(1:3, 2:4, x_name = "my_var"), "my_var")
})

# has_n_unique_values() ---------------------------------------------------

test_that("has_n_unique_values() invisibly returns TRUE when valid", {
  expect_invisible_true(has_n_unique_values(c("a", "b", "a"), 2))
  expect_invisible_true(has_n_unique_values(1:5, 5L))
  expect_invisible_true(has_n_unique_values("a", 1, x_name = "single"))
})

test_that("has_n_unique_values() errors when count is wrong", {
  expect_error(has_n_unique_values(c("a", "b", "a"), 3), "unique value")
  expect_error(has_n_unique_values(1:5, 1, x_name = "my_var"), "my_var")
})

# has_expected_columns() --------------------------------------------------

test_that("has_expected_columns() invisibly returns TRUE when valid", {
  df <- data.frame(
    a = 1:3,
    b = c("x", "y", "z"),
    c = c(1.5, 2.5, 3.5),
    d = as.Date("2020-01-01") + 0:2,
    stringsAsFactors = FALSE
  )

  # No specs
  expect_invisible_true(has_expected_columns(df))
  expect_invisible_true(has_expected_columns(df, NULL, x_name = "y"))

  # Names only
  expect_invisible_true(has_expected_columns(df, c("a", "b")))

  # Names with types
  expect_invisible_true(has_expected_columns(
    df,
    c(a = "integer", b = "character", c = "double", d = "Date")
  ))

  # Mixed names and typed columns
  expect_invisible_true(has_expected_columns(df, c("a", b = "character")))
})

test_that("has_expected_columns() errors if input is not a data frame", {
  expect_error(
    has_expected_columns(1:3, x_name = "y"),
    "`y` must be a data frame"
  )
  expect_error(
    has_expected_columns(list(a = 1), "a", "z"),
    "`z` must be a data frame"
  )
  expect_error(has_expected_columns(NULL), "`Input` must be a data frame.")
})

test_that("has_expected_columns() errors if columns are missing", {
  df <- data.frame(a = 1:3, b = c("x", "y", "z"))

  expect_error(has_expected_columns(df, "z"), "missing 1 expected column")
  expect_error(has_expected_columns(df, c("a", "y", "z")), "missing 2")
  expect_error(has_expected_columns(df, c(z = "integer")), "missing 1")
})

test_that("has_expected_columns() errors if column types are wrong", {
  df <- data.frame(a = 1:3, b = c("x", "y", "z"), stringsAsFactors = FALSE)

  expect_error(
    has_expected_columns(df, c(a = "character")),
    "incorrect type"
  )
  expect_error(
    has_expected_columns(df, c(a = "integer", b = "numeric")),
    "1 column"
  )
  expect_error(
    has_expected_columns(df, c(a = "character", b = "numeric")),
    "2 columns"
  )
})

# is_valid_datetime() -----------------------------------------------------

test_that("is_valid_datetime() returns TRUE for valid datetimes", {
  expect_true(is_valid_datetime("2018-02-12"))
  expect_true(is_valid_datetime("2018-02-12 23:20:50"))
  expect_true(is_valid_datetime("2018-02-12T23:20:50Z"))
  expect_true(is_valid_datetime(Sys.time()))
  expect_true(is_valid_datetime(Sys.Date()))
})

test_that("is_valid_datetime() handles half-bounded '..'", {
  expect_true(is_valid_datetime("..", bounding = TRUE))
  expect_false(is_valid_datetime("..", bounding = FALSE))
})

test_that("is_valid_datetime() returns FALSE for invalid datetimes", {
  expect_false(is_valid_datetime("not a date"))
  expect_false(is_valid_datetime(NA_character_))
  expect_false(is_valid_datetime("abc", bounding = TRUE))
})

# is_valid_single_time() --------------------------------------------------

test_that("is_valid_single_time() invisibly returns TRUE when valid", {
  # Single date-time
  expect_invisible_true(is_valid_single_time("2018-02-12T23:20:50Z"))
  expect_invisible_true(is_valid_single_time("2018-02-12"))

  # Bounded interval
  expect_invisible_true(is_valid_single_time(
    "2018-02-12T00:00:00Z/2018-03-18T12:31:12Z"
  ))

  # Half-bounded intervals
  expect_invisible_true(is_valid_single_time("2018-02-12T00:00:00Z/.."))
  expect_invisible_true(is_valid_single_time("../2018-03-18T12:31:12Z"))

  # Durations
  expect_invisible_true(is_valid_single_time("P1M"))
  expect_invisible_true(is_valid_single_time("PT36H"))

  # Date-time objects
  expect_invisible_true(is_valid_single_time(Sys.time()))
  expect_invisible_true(is_valid_single_time(Sys.Date()))
})

test_that("is_valid_single_time() errors if length is not 1", {
  expect_error(is_valid_single_time(c("2018-02-12", "2018-02-13")), "length 1")
  expect_error(is_valid_single_time(character(0)), "length 1")
})

test_that("is_valid_single_time() errors on invalid character input", {
  expect_error(is_valid_single_time("not a date"), "invalid")
  expect_error(is_valid_single_time("2018-02-12/not a date"), "invalid")
  expect_error(is_valid_single_time("../not a date"), "invalid")
})

test_that("is_valid_single_time() errors if there is more than one '/'", {
  expect_error(
    is_valid_single_time("2018-02-12/2018-02-13/2018-02-14"),
    "exactly one or two"
  )
})

test_that("is_valid_single_time() errors if the interval is out of order", {
  expect_error(
    is_valid_single_time("2018-03-18T12:31:12Z/2018-02-12T00:00:00Z"),
    "must not be after"
  )
})

test_that("is_valid_single_time() errors on non-datetime, non-character input", {
  expect_error(is_valid_single_time(list(1)))
  expect_error(is_valid_single_time(TRUE))
})

# is_valid_time() ---------------------------------------------------------

test_that("is_valid_time() invisibly returns TRUE for a single valid time", {
  expect_invisible_true(is_valid_time("2018-02-12T23:20:50Z"))
  expect_invisible_true(is_valid_time("2018-02-12/2018-03-18"))
  expect_invisible_true(is_valid_time("P1M"))
  expect_invisible_true(is_valid_time(Sys.time()))
})

test_that("is_valid_time() invisibly returns TRUE for two valid times", {
  expect_invisible_true(is_valid_time(c("2018-02-12", "2018-03-18")))
  expect_invisible_true(is_valid_time(
    c("2018-02-12T00:00:00Z", "2018-03-18T12:31:12Z")
  ))
  expect_invisible_true(is_valid_time(as.Date(c("2018-02-12", "2018-03-18"))))
  expect_invisible_true(is_valid_time(
    as.POSIXct(c("2018-02-12", "2018-03-18"), tz = "UTC")
  ))
})

test_that("is_valid_time() errors if a single time is invalid", {
  expect_error(is_valid_time("not a date"))
  expect_error(is_valid_time(TRUE))
})

test_that("is_valid_time() errors if either of two times is invalid", {
  expect_error(is_valid_time(c("2018-02-12", "not a date")), "date-time")
  expect_error(is_valid_time(c("not a date", "2018-02-12")), "date-time")
})

test_that("is_valid_time() errors if length is greater than 2", {
  expect_error(
    is_valid_time(c("2018-02-12", "2018-02-13", "2018-02-14")),
    "greater than 2"
  )
})

test_that("is_valid_time() errors on a zero-length input", {
  expect_error(is_valid_time(character(0)), "length 2")
})

# is_valid_monitoring_location_id() ---------------------------------------

test_that("is_valid_monitoring_location_id() invisibly returns TRUE when valid", {
  expect_invisible_true(is_valid_monitoring_location_id("USGS-02238500"))
  expect_invisible_true(is_valid_monitoring_location_id(
    c("USGS-02238500", "USGS-01646500")
  ))
  expect_invisible_true(is_valid_monitoring_location_id(
    c("USGS-02238500", "USGS-01646500"),
    length = 2
  ))
  expect_invisible_true(is_valid_monitoring_location_id("USGS-02238500", 1))
})

test_that("is_valid_monitoring_location_id() errors on non-character input", {
  expect_error(is_valid_monitoring_location_id(2238500), "must have be class")
  expect_error(is_valid_monitoring_location_id(NULL))
})

test_that("is_valid_monitoring_location_id() errors on wrong length", {
  expect_error(
    is_valid_monitoring_location_id("USGS-02238500", length = 2),
    "must have length 2"
  )
  expect_error(
    is_valid_monitoring_location_id(
      c("USGS-02238500", "USGS-01646500"),
      length = 1
    ),
    "must have length 1"
  )
})

test_that("is_valid_monitoring_location_id() errors on invalid syntax", {
  expect_error(
    is_valid_monitoring_location_id("02238500"),
    "valid syntax"
  )
  expect_error(is_valid_monitoring_location_id("USGS02238500"), "valid syntax")
  expect_error(is_valid_monitoring_location_id("USGS-"), "valid syntax")
  expect_error(is_valid_monitoring_location_id("-02238500"), "valid syntax")
  expect_error(
    is_valid_monitoring_location_id(c("USGS-02238500", "bad")),
    "valid syntax"
  )
})

# is_valid_parameter_code() -----------------------------------------------

test_that("is_valid_parameter_code() invisibly returns TRUE when valid", {
  skip_if_not_installed("dataRetrieval")

  expect_invisible_true(is_valid_parameter_code("00060"))
  expect_invisible_true(is_valid_parameter_code(c("00060", "00065")))
  expect_invisible_true(is_valid_parameter_code(
    c("00060", "00065"),
    length = 2
  ))
  expect_invisible_true(is_valid_parameter_code("72019", length = 1))
})

test_that("is_valid_parameter_code() errors on non-character input", {
  expect_error(is_valid_parameter_code(60), "must have be class")
  expect_error(is_valid_parameter_code(NULL))
})

test_that("is_valid_parameter_code() errors on wrong length", {
  expect_error(
    is_valid_parameter_code("00060", length = 2),
    "must have length 2"
  )
  expect_error(
    is_valid_parameter_code(c("00060", "00065"), length = 1),
    "must have length 1"
  )
})

test_that("is_valid_parameter_code() errors if not 5 characters", {
  expect_error(is_valid_parameter_code("60"), "5 characters")
  expect_error(is_valid_parameter_code("000600"), "5 characters")
  expect_error(is_valid_parameter_code(c("00060", "6")), "5 characters")
})

test_that("is_valid_parameter_code() errors if code does not exist", {
  skip_if_not_installed("dataRetrieval")

  expect_error(is_valid_parameter_code("abcde"), "valid parameter code")
  expect_error(is_valid_parameter_code(c("00060", "abcde")), "valid parameter")
})
