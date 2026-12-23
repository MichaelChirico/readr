es_MX <- locale("es", decimal_mark = ",")

test_that("non-numeric integer/double matches fail", {
  expect_equal(n_problems(parse_double("d")), 1)
  expect_equal(n_problems(parse_integer("d")), 1)
})

test_that("partial integer/double matches fail", {
  expect_equal(n_problems(parse_double("3d")), 1)
  expect_equal(n_problems(parse_integer("3d")), 1)
})

test_that("parse functions converts NAs", {
  expect_equal(parse_double(c("1.5", "NA")), c(1.5, NA))
})

test_that("leading/trailing ws ignored when parsing", {
  expect_equal(parse_double(c(" 1.5", "1.5", "1.5 ")), rep(1.5, 3))
  expect_equal(read_csv(I("x\n 1.5\n1.5\n1.5 \n"))$x, rep(1.5, 3))
})

test_that("lone - or decimal marks are not numbers", {
  expect_equal(guess_parser("-"), "character")
  expect_equal(guess_parser("."), "character")
  expect_equal(guess_parser(",", locale = es_MX), "character")

  expect_equal(n_problems(parse_number(c(".", "-"))), 2)
})

test_that("Numbers with trailing characters are parsed as characters", {
  expect_equal(guess_parser("13T"), "character")
  expect_equal(guess_parser(c("13T", "13T", "10N")), "character")
})

test_that("problems() returns the full failed string if parsing fails (548)", {
  skip_if_edition_first()
  probs <- problems(read_tsv("x\n1\nx", na = "", col_types = "n", lazy = FALSE))
  expect_equal(probs$row, 3)
  expect_equal(probs$expected, "a number")
  expect_equal(probs$actual, "x")
})

# Leading zeros -----------------------------------------------------------

test_that("leading zeros are not numbers", {
  expect_equal(guess_parser("0"), "double")
  expect_equal(guess_parser("0."), "double")
  expect_equal(guess_parser("0001"), "character")
})

# Flexible number parsing -------------------------------------------------
test_that("col_number only takes first number", {
  expect_equal(parse_number("XYZ 123,000 BLAH 456"), 123000)
})

test_that("col_number helps with currency", {
  expect_equal(parse_number("$1,000,000.00"), 1e6)
  expect_equal(parse_number("$1.000.000,00", locale = es_MX), 1e6)
})

test_that("invalid numbers don't parse", {
  expect_warning(x <- parse_number(c("..", "--", "3.3.3", "4-1")))
  expect_equal(n_problems(x), 2)
  expect_equal(c(x), c(NA, NA, 3.3, 4.0))
})

test_that("number not guess if leading/trailing", {
  expect_equal(guess_parser("X1"), "character")
  expect_equal(parse_number("X1"), 1)

  expect_equal(guess_parser("1X"), "character")
  expect_equal(parse_number("1X"), 1)
})

# Decimal comma -----------------------------------------------------------

test_that("parse_vector passes along decimal_mark", {
  expect_equal(parse_double("1,5", locale = es_MX), 1.5)
})

test_that("type_convert passes along decimal_mark", {
  df <- data.frame(x = "1,5", stringsAsFactors = FALSE)
  out <- type_convert(df, locale = es_MX)

  expect_equal(out$x, 1.5)
})

test_that("read_tsv passes on decimal_mark", {
  out <- read_tsv(I("x\n1,5"), locale = es_MX)
  expect_equal(out$x, 1.5)
})

# Negative numbers -----------------------------------------------------------

test_that("negative numbers return negative values", {
  expect_equal(parse_number("-2"), -2)

  expect_equal(parse_number("-100,000.00"), -100000)
})

# Large numbers -------------------------------------------------------------

test_that("large numbers are parsed properly", {
  expect_equal(parse_double("100000000000000000000"), 1e20)

  expect_equal(
    parse_double("1267650600228229401496703205376"),
    1.267650600228229401496703205376e+30
  )

  expect_equal(parse_double("100000000000000000000", locale = es_MX), 1e20)

  expect_equal(
    parse_double("1267650600228229401496703205376", locale = es_MX),
    1.267650600228229401496703205376e+30
  )
})

# Scientific Notation -------------------------------------------------------

test_that("scientific notation is parsed properly", {
  expect_equal(parse_number("1e20"), 1e20)
  expect_equal(parse_number("3e2"), 300)
  expect_equal(parse_number("1e+20"), 1e20)
  expect_equal(parse_number("3e+2"), 300)
  expect_equal(parse_number("3e0"), 3)
  expect_equal(parse_number("ignore17e4ignore"), 170000)
  expect_equal(parse_number("1.2345e4"), 12345)
  expect_equal(parse_number("-5.4e3"), -5400)
  expect_equal(parse_number("0E12"), 0)
  expect_equal(parse_number("17E-5"), 0.00017)
  expect_equal(parse_number("-17E-5"), -0.00017)
  expect_equal(parse_number("-17E-5-5"), -0.00017)
  expect_equal(parse_number("1.2E-3"), 0.0012)
})

test_that("parse_double() preserves small doubles and underflows cleanly", {
  vals <- c(
    "1e-307",
    "1e-308",
    "-1.234e-305",
    "1.2345678901234567e-300",
    "5.725571222524577e-300",
    "2.2250738585072014e-308",
    "1e-320",
    "5.00000000000000000e-324",
    "5e-324",
    "2.5e-324"
  )
  expected <- as.numeric(vals)
  underflow <- c("1e-324", "1e-350", "1e-351", "1e-400", "-1e-400")

  res <- parse_double(c(vals, underflow))
  expect_equal(
    res[seq_along(expected)] / expected,
    rep(1, length(expected)),
    tolerance = 1e-14
  )
  expect_identical(
    res[length(vals) + seq_along(underflow)],
    rep(0, length(underflow))
  )
  expect_identical(1 / res[[length(res)]], -Inf)

  res_comma <- parse_double("5,725571222524577e-300", locale = es_MX)
  expect_equal(res_comma / 5.725571222524577e-300, 1, tolerance = 1e-14)

  # Edition 1 read_csv() uses readr's own double parser directly
  res_ed1 <- with_edition(
    1,
    read_csv(
      I(paste(c("x", vals, underflow), collapse = "\n")),
      col_types = "d",
      show_col_types = FALSE
    )$x
  )
  expect_equal(
    res_ed1[seq_along(expected)] / expected,
    rep(1, length(expected)),
    tolerance = 1e-14
  )
  expect_identical(
    res_ed1[length(vals) + seq_along(underflow)],
    rep(0, length(underflow))
  )

  # type_convert() also uses readr's double parser
  df_conv <- suppressMessages(type_convert(data.frame(
    x = vals,
    stringsAsFactors = FALSE
  )))
  expect_equal(
    df_conv$x / expected,
    rep(1, length(expected)),
    tolerance = 1e-14
  )
})

test_that("parse_double() handles large positive exponents and overflow to Inf", {
  res <- parse_double(c(
    "1e308",
    "0.1e309",
    paste0("1", strrep("0", 308)),
    "1.7976931348623157e308",
    "-1.7976931348623157e308",
    "1e309",
    "2e308",
    "-2e308",
    "1e400",
    "-1e400",
    "0e400",
    "-0e400"
  ))
  expect_equal(res[[1L]] / 1e308, 1, tolerance = 1e-14)
  expect_equal(res[[2L]] / 1e308, 1, tolerance = 1e-14)
  expect_equal(res[[3L]] / 1e308, 1, tolerance = 1e-14)
  expect_equal(res[[4L]] / .Machine$double.xmax, 1, tolerance = 1e-14)
  expect_equal(res[[5L]] / -.Machine$double.xmax, 1, tolerance = 1e-14)
  expect_identical(res[[6L]], Inf)
  expect_identical(res[[7L]], Inf)
  expect_identical(res[[8L]], -Inf)
  expect_identical(res[[9L]], Inf)
  expect_identical(res[[10L]], -Inf)
  expect_identical(res[[11L]], 0)
  expect_identical(res[[12L]], 0)
  expect_identical(1 / res[[12L]], -Inf)
})

test_that("parse_double() preserves precision with leading zeros and long mantissas", {
  vals <- c(
    "0.00000000000000000001",
    "0.0000000000000000015",
    "0.000000000000001234568",
    "0.00000000000000000000123456789012345",
    "00000000000000000001",
    "00000000000000000123",
    "000000000000000000123",
    "00000000000000000000123456789012345",
    paste0("1", strrep("0", 320), "e-320"),
    "1e+0000000000000000001",
    "1e-0000000000000000005"
  )
  expected <- as.numeric(vals)
  expect_equal(
    parse_double(vals) / expected,
    rep(1, length(expected)),
    tolerance = 1e-14
  )
})

test_that("parse_double() handles huge exponents without integer overflow or crash", {
  res <- parse_double(c(
    "1e2147483648",
    "-1e2147483648",
    "1e-2147483648",
    "-1e-2147483648",
    "1e4294967296",
    "1e-4294967296",
    "0e2147483648",
    "1e9223372036854775808",
    "1e99999999999999999999",
    "1e-99999999999999999999"
  ))
  expect_identical(res, c(Inf, -Inf, 0, 0, Inf, 0, 0, Inf, Inf, 0))
  expect_identical(1 / res[[4L]], -Inf)
})

test_that("parse_double() rejects bare signs and dangling exponents", {
  bad <- c(
    "1e",
    "1e+",
    "1e-",
    "0e+",
    "1e+x",
    "1d",
    "1f",
    "1s",
    "1l",
    "+",
    "-",
    ".",
    "-.",
    "+.",
    ".e5"
  )
  res <- suppressWarnings(parse_double(bad))
  expect_identical(as.numeric(res), rep(NA_real_, length(bad)))
  expect_identical(nrow(problems(res)), length(bad))
  expect_identical(
    problems(suppressWarnings(parse_double(".")))$expected,
    "a double"
  )

  ws_bad <- c(" ", " +", " -", " .", " -.")
  res_ws <- suppressWarnings(parse_double(
    ws_bad,
    trim_ws = FALSE,
    na = character()
  ))
  expect_identical(as.numeric(res_ws), rep(NA_real_, length(ws_bad)))
  expect_identical(nrow(problems(res_ws)), length(ws_bad))

  char_cases <- c(
    "1e+x",
    "1d",
    "1f",
    "1s",
    "1l",
    "+",
    "-",
    ".",
    "-.",
    "+.",
    ".e5"
  )
  expect_identical(
    unname(vapply(char_cases, guess_parser, character(1L))),
    rep("character", length(char_cases))
  )
})

test_that("datetime seconds parsing handles bare decimals and trailing exponent markers", {
  bad_time <- suppressWarnings(parse_time("12:30:.", "%H:%M:%OS"))
  expect_true(is.na(bad_time))
  expect_identical(n_problems(bad_time), 1L)

  expect_identical(
    parse_time("12:30:10e+", "%H:%M:%OSe+"),
    hms::hms(10, 30, 12)
  )
  expect_identical(
    parse_datetime("2020-01-01T12:30:10EST", "%Y-%m-%dT%H:%M:%OS%Z"),
    as.POSIXct("2020-01-01 17:30:10", tz = "UTC")
  )

  bad_dt <- suppressWarnings(parse_datetime("2020-01-01T12:30 +Z"))
  expect_true(is.na(bad_dt))
  expect_identical(n_problems(bad_dt), 1L)
})
