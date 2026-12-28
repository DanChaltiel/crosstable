test_that("labels persist during row operations without changing values", {
  xs = list(as.difftime(c(1, 2, NA), units = "days"), glue::glue("{1:3} days"))
  if (requireNamespace("hms", quietly = TRUE)) {
    xs = c(xs, list(hms::hms(seconds = c(1, 2, NA))))
  }

  for (x in xs) {
    df = tibble::tibble(x, id = 1:3)
    labelled = apply_labels(df, x = "A label")
    expect_identical(class(labelled$x), c(class(x), "ct_labelled"))
    expect_identical(remove_labels(labelled$x), x)
    expect_identical(set_label(labelled$x, "A label"), labelled$x)

    operations = list(
      function(d) dplyr::filter(d, id != 2),
      function(d) dplyr::slice(d, c(3, 1)),
      function(d) dplyr::arrange(d, x),
      function(d) dplyr::left_join(tibble::tibble(id = c(3, 1)), d, by = "id"),
      function(d) d %>% dplyr::filter(id != 2) %>%
        dplyr::arrange(dplyr::desc(id)) %>% dplyr::filter(TRUE)
    )
    for (operation in operations) {
      actual = operation(labelled)$x
      expect_identical(get_label(actual), "A label")
      expect_identical(remove_labels(actual), operation(df)$x)
    }
    # Combining labelled and unlabelled vectors must not change their values.
    expect_identical(remove_labels(dplyr::bind_rows(labelled, df)$x),
                     dplyr::bind_rows(df, df)$x)
  }
})

test_that("unsupported classes keep the attribute-only behavior", {
  xs = list(1:3, factor(c("a", "b")), as.Date("2026-01-01"),
            structure(as.difftime(1:2, units = "days"),
                      class = c("custom_duration", "difftime")))
  if (requireNamespace("survival", quietly = TRUE)) {
    xs = c(xs, list(survival::Surv(1:3, c(1, 0, 1))))
  }
  for (x in xs) {
    expected = x
    attr(expected, "label") = "A label"
    expect_identical(set_label(x, "A label"), expected)
  }
})

test_that("mixed binding preserves difftime unit conversions", {
  x = as.difftime(1:3, units = "days")
  y = as.difftime(1:3, units = "hours")
  expected = dplyr::bind_rows(tibble::tibble(x), tibble::tibble(x = y))$x
  actual = dplyr::bind_rows(tibble::tibble(x = set_label(x, "A label")),
                            tibble::tibble(x = y))$x
  expect_identical(remove_labels(actual), expected)
})

test_that("persistent labels do not change stratified crosstable output", {
  df = tibble::tibble(duration = as.difftime(c(1:5, NA), units = "days"),
                      text = glue::glue("{c('A', 'B', 'C', 'A', 'B', 'C')}"),
                      g = rep(c("A", "B"), 3))
  if (requireNamespace("hms", quietly = TRUE)) {
    df$time = hms::hms(seconds = c(1:5, NA))
  }
  cols = setdiff(names(df), "g")
  labelled = set_label(df, "A label")
  labelled = dplyr::filter(labelled, dplyr::row_number() != 2)
  ref = dplyr::filter(df, dplyr::row_number() != 2)
  for (col in names(ref)) attr(ref[[col]], "label") = "A label"
  expect_identical(crosstable(labelled, dplyr::all_of(cols), by = g, total = TRUE, unique_numeric = 0),
                   crosstable(ref, dplyr::all_of(cols), by = g, total = TRUE, unique_numeric = 0))
})
