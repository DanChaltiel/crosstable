test_that("list attribute snapshot normalization preserves other output", {
  x = c(
    ' - attr(*, "debug")= List of 3',
    '  ..- attr(*, "dimnames")= List of 1 ',
    ' - attr(*, "by_levels")= List of 1',
    ' - attr(*, "debug")=List of 3',
    ' - attr(*, "names")= chr "x"',
    ' $ x: chr "List of 1"'
  )
  expected = x
  expected[1:3] = c(
    ' - attr(*, "debug")=List of 3',
    '  ..- attr(*, "dimnames")=List of 1 ',
    ' - attr(*, "by_levels")=List of 1'
  )
  expect_identical(normalize_str_snapshot(x), expected)
})
