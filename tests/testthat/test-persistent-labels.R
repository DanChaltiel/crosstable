# Compare labelled results with the original vector, including its attributes.
check_persistent_labels = function(x) {
  labelled = set_label(x, "A label")
  expect_identical(class(labelled), c(class(x), "ct_labelled"))
  expect_identical(remove_labels(labelled), x)
  expect_identical(set_label(labelled, "A label"), labelled)
  expect_identical(get_label(set_label(labelled, "New label")), "New label")
  expect_false(inherits(labelled, "vctrs_vctr"))

  df = tibble::tibble(x = x, id = seq_along(x))
  labelled_df = apply_labels(df, x = "A label")
  expect_identical(labelled_df$x, labelled)

  operations = list(
    function(d) dplyr::filter(d, TRUE),
    function(d) dplyr::filter(d, id != 2),
    function(d) dplyr::slice(d, c(3, 1, 1)),
    function(d) dplyr::slice(d, 0),
    function(d) dplyr::arrange(d, dplyr::desc(id)),
    function(d) dplyr::left_join(
      tibble::tibble(id = c(3, 1)), d, by = "id"
    ),
    function(d) {
      d = dplyr::filter(d, id != 2)
      d = dplyr::arrange(d, dplyr::desc(id))
      dplyr::filter(d, TRUE)
    }
  )
  for (operation in operations) {
    expected = operation(df)$x
    actual = operation(labelled_df)$x
    expect_identical(get_label(actual), "A label")
    expect_true(inherits(actual, "ct_labelled"))
    expect_identical(remove_labels(actual), expected)
  }

  # These operations may drop labels, but must not change the underlying data.
  combined = dplyr::bind_rows(labelled_df, df)$x
  expect_identical(remove_labels(combined), dplyr::bind_rows(df, df)$x)
  # Compare conversions with the previous attribute-only labelling behavior.
  ref = x
  attr(ref, "label") = "A label"
  expect_identical(as.character(labelled), as.character(ref))
}

test_that("difftime labels persist through row operations", {
  x = as.difftime(c(1, 2, NA), units = "days")
  check_persistent_labels(x)
})

test_that("glue labels persist through row operations", {
  check_persistent_labels(glue::glue("{1:3} days"))
})

test_that("hms labels persist through row operations", {
  skip_if_not_installed("hms")
  check_persistent_labels(hms::hms(seconds = c(1, 2, NA)))
})

test_that("integer64 labels persist without losing precision", {
  skip_if_not_installed("bit64")
  x = bit64::as.integer64(c("9007199254740992", "9007199254740993", NA))
  check_persistent_labels(x)
})

test_that("unsupported classes keep the attribute-only behavior", {
  xs = list(
    c(1, 2), c(TRUE, FALSE), c("a", "b"), factor(c("a", "b")),
    ordered(c("a", "b")), as.Date("2026-01-01") + 0:1,
    as.POSIXct("2026-01-01", tz = "UTC") + 0:1,
    matrix(1:4, nrow = 2),
    structure(as.difftime(1:2, units = "days"),
              class = c("custom_duration", "difftime"))
  )
  for (x in xs) {
    expected = x
    attr(expected, "label") = "A label"
    expect_identical(set_label(x, "A label"), expected)
  }
  df = data.frame(x = 1:2)
  expected = df
  attr(expected, "label") = "A label"
  expect_identical(set_label(df, "A label", object = TRUE), expected)
})

test_that("Surv objects retain their original class and attributes", {
  skip_if_not_installed("survival")
  x = survival::Surv(1:3, c(1, 0, 1))
  expected = x
  attr(expected, "label") = "A label"
  expect_identical(set_label(x, "A label"), expected)
})

test_that("persistent labels do not change difftime unit conversions", {
  x = as.difftime(1:3, units = "days")
  y = as.difftime(1:3, units = "hours")
  expected = dplyr::bind_rows(tibble::tibble(x), tibble::tibble(x = y))$x
  actual = dplyr::bind_rows(
    tibble::tibble(x = set_label(x, "A label")),
    tibble::tibble(x = set_label(y, "A label"))
  )$x
  expect_identical(remove_labels(actual), expected)
})

test_that("persistent labels do not change crosstable output", {
  xs = list(
    as.difftime(c(1:5, NA), units = "days"),
    glue::glue("{c('A', 'B', 'C', 'A', 'B', 'C')}")
  )
  if (requireNamespace("hms", quietly = TRUE)) {
    xs = c(xs, list(hms::hms(seconds = c(1:5, NA))))
  }
  for (x in xs) {
    labelled = set_label(x, "A label")
    df = tibble::tibble(x = labelled, g = rep(c("A", "B"), 3))
    df = dplyr::filter(df, dplyr::row_number() != 2)
    ref = df
    ref$x = remove_labels(ref$x)
    attr(ref$x, "label") = "A label"
    expect_identical(
      crosstable(df, x, unique_numeric = 0),
      crosstable(ref, x, unique_numeric = 0)
    )
    expect_identical(
      crosstable(df, x, by = g, total = TRUE, unique_numeric = 0),
      crosstable(ref, x, by = g, total = TRUE, unique_numeric = 0)
    )
  }
})
