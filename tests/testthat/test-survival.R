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


test_that("Reverse KM follow-up uses the range of complete observed times", {
  surv = survival::Surv(c(2, 4, 6, 8, 100, NA), c(1, 0, 0, 0, NA, 0))
  x = summarize_survival_single(surv, 0, digits=2, followup=TRUE)
  expect_equal(x$value[x$variable=="Median follow up [min ; max]"], "6 [2 ; 8]")
  expect_equal(x$value[x$variable=="NA"], "2")
  expect_equal(.reverse_surv(surv)[, 2], 1-surv[, 2])
  expect_equal(.format_followup(survival::Surv(1:4, rep(1, 4)), NA, 2),
               "NA [1 ; 4]")
  for(event in c(0, 1)){
    s = survival::Surv(c(2, 4, 6, 8), rep(event, 4))
    x = summarize_survival_single(s, 0, digits=2, followup=TRUE)
    expected = if(event==0) "5 [2 ; 8]" else "NA [2 ; 8]"
    expect_equal(x$value[x$variable=="Median follow up [min ; max]"], expected)
  }
})

test_that("Unsupported survival types are skipped with the existing warning", {
  df = tibble(x=1:4,
              counting=survival::Surv(0:3, 1:4, c(0, 1, 0, 1)),
              left=survival::Surv(1:4, c(0, 1, 0, 1), type="left"),
              multi=survival::Surv(1:4, factor(c("censor", "A", "B", "A"))))
  expect_warning(ct <- crosstable(df, followup=TRUE),
                 class="crosstable_wrong_col_class_warning")
  expect_equal(unique(ct$.id), "x")
})

test_that("Survival missing counts and empty strata are handled consistently", {
  df = tibble(s=survival::Surv(c(2, 4, 6, NA), c(1, 0, 0, 0)),
              g=factor(c("B", "B", "B", "A"), levels=c("B", "A", "C")))
  ct = crosstable(df, s, by=g, times=0, followup=TRUE, total=TRUE, showNA="always")
  expect_equal(ct$B[ct$variable=="Median follow up [min ; max]"], "5 [2 ; 6]")
  expect_true(is.na(ct$A[ct$variable=="Median survival"]))
  expect_equal(ct$A[ct$variable=="NA"], "1")
  expect_equal(ct$B[ct$variable=="NA"], "0")
  expect_equal(ct$Total[ct$variable=="NA"], "1")
  expect_true(all(ct[["NA"]]=="no NA"))
  single = crosstable(df, s, times=0, followup=TRUE, showNA="always")
  expect_equal(ct$Total, single$value)
  expect_false("NA" %in% crosstable(df, s, times=0, showNA="no")$variable)
  expect_equal(crosstable(df[1:3, ], s, times=0, showNA="always")$value[3], "0")
})

test_that("Stratified survival retains common timefix and named strata", {
  surv = survival::Surv(c(100+1e-8, 200, 100, 200, NA), c(1, 0, 1, 0, 0))
  by = factor(c("B", "B", "A", "A", "C"), levels=c("B", "C", "A", "D"))
  x = summarize_survival_by(surv, by, times=100, followup=TRUE, total=1,
                             digits=2, showNA="always", test=FALSE, test_args=NULL,
                             effect=FALSE, effect_args=NULL)
  expect_equal(x$A[x$variable=="t=100"], "0.50 (1/2)")
  expect_equal(x$B[x$variable=="t=100"], "0.50 (1/2)")
  expect_true(is.na(x$C[x$variable=="t=100"]))
  expect_equal(x$C[x$variable=="NA"], "1")
  expect_equal(x$Total[x$variable=="NA"], "1")
  expect_equal(x$A[x$variable=="Median follow up [min ; max]"], "200 [100 ; 200]")
})

test_that("Stratified survival handles no complete cases", {
  surv = survival::Surv(c(10, NA), c(1, 0))
  by = c(NA, "A")
  x = summarize_survival_by(surv, by, times=0, followup=TRUE, total=1,
                             digits=2, showNA="no", test=FALSE, test_args=NULL,
                             effect=FALSE, effect_args=NULL)
  expect_equal(x$variable, c("t=0", "Median follow up [min ; max]", "Median survival"))
  expect_true(all(is.na(x$A)))
  expect_equal(x$A, x$Total)
})

test_that("Empty survival strata are retained with showNA='no'", {
  df = tibble(s=survival::Surv(c(1, 2, NA, NA), c(1, 0, 0, 0)),
              g=c("A", "A", "B", "C"))
  ct = crosstable(df, s, by=g, times=0, showNA="no")
  expect_true(all(c("B", "C") %in% names(ct)))
  expect_true(all(is.na(ct$B)))
  expect_true(all(is.na(ct$C)))
})

test_that("Survival totals and comparisons use the intended populations", {
  surv = survival::Surv(c(2, 4, 6, 3, 5, 7, 8, NA),
                        c(1, 0, 1, 1, 1, 0, 0, 0))
  by = factor(c("A", "A", "A", "B", "B", "B", NA, "B"))
  times = c(0, 3, 6)
  test_args = crosstable_test_args()
  effect_args = crosstable_effect_args()
  grouped = function(showNA, compare=FALSE) {
    summarize_survival_by(surv, by, times, followup=TRUE,
                          total=1, digits=2, showNA=showNA,
                          test=compare, test_args=test_args,
                          effect=compare, effect_args=effect_args)
  }

  complete = !is.na(surv) & !is.na(by)
  s = surv[complete]
  g = by[complete]
  expected_test = test_args$test_display(test_survival_logrank(s~g),
                                        digits=test_args$plim, method=test_args$show_method)
  expected_effect = effect_args$effect_display(effect_survival_coxph(s, by=g),
                                               digits=effect_args$digits)

  for(showNA in c("no", "ifany", "always")){
    descriptive = grouped(showNA)
    compared = grouped(showNA, compare=TRUE)
    population = if(showNA=="no") surv[!is.na(by)] else surv
    single = summarize_survival_single(population, times,
                                       digits=2, followup=TRUE, showNA=showNA)
    expect_equal(descriptive$Total, single$value)
    expect_equal(compared[names(descriptive)], descriptive)
    expect_equal(unique(compared$test), expected_test)
    expect_equal(unique(compared$effect), expected_effect)
  }
})
