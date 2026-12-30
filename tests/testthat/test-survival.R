test_that("Requested survival times are sorted and deduplicated", {
  surv = survival::Surv(c(1, 2, 1, 3), c(1, 0, 0, 1))
  by = c("A", "A", "B", "B")
  times = c(4, 1, 2, 0, 3, 1)

  single = function(times) {
    summarize_survival_single(surv, times, digits=2, followup=FALSE)
  }
  grouped = function(times) {
    summarize_survival_by(surv, by, times, followup=FALSE, total=1,
                          digits=2, showNA="no", test=FALSE, test_args=NULL,
                          effect=FALSE, effect_args=NULL)
  }

  expect_equal(single(times), single(0:4))
  expect_equal(grouped(times), grouped(0:4))
  expect_identical(grouped(times)$variable, c("t=0", "t=1", "t=2", "t=3", "t=4", "Median survival"))
  expect_error(single(c(1, NA)))
  expect_error(grouped(c(1, NA)))
})


test_that("Survival estimates respect the observed follow-up in each group", {
  surv = survival::Surv(c(1, 2, 1, 3), c(1, 0, 0, 1))
  by = c("A", "A", "B", "B")

  x = summarize_survival_by(surv, by, 0:4, followup=FALSE, total=1,
                             digits=2, showNA="no", test=FALSE, test_args=NULL,
                             effect=FALSE, effect_args=NULL)

  expect_equal(x$A[1:5], c("1.00 (0/2)", "0.50 (1/2)", "0.50 (0/1)", "NA (0/0)", "NA (0/0)"))
  expect_equal(x$B[1:5], c("1.00 (0/2)", "1.00 (0/2)", "1.00 (0/1)", "0 (1/1)", "0 (0/0)"))
  expect_equal(x$Total[1:5], c("1.00 (0/4)", "0.75 (1/4)", "0.75 (0/2)", "0 (1/1)", "0 (0/0)"))

  single = summarize_survival_single(surv[1:2], c(0, 3), digits=2, followup=FALSE)
  expect_equal(single$value[1:2], c("1.00 (0/2)", "NA (1/0)"))
})
