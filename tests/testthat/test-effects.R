
# Categorical variables ---------------------------------------------------

test_that("Effects: categorical variables", {
  set.seed(0)
  e_args = crosstable_effect_args()

  # e_args$effect_tabular = effect_odds_ratio (default)
  x=crosstable(mtcars3, am, by=vs, effect=T, effect_args=e_args)
  expect_match(x$effect[1], "0.19 [0.02 to 1.11]", fixed=TRUE)

  e_args$effect_tabular = effect_relative_risk
  x = crosstable(mtcars3, am~vs, effect=T, effect_args=e_args) %>%
    expect_warning2(class="crosstable_effect_error_warning")
  expect_match(attr(x, "obj")$effect[1], "0.56 [CI error]", fixed=TRUE)
  x = crosstable(mtcars3, am~fct_rev(vs), effect=T, effect_args=e_args)
  expect_match(x$effect[1], "2.96 [0.94 to 17.27]", fixed=TRUE)

  e_args$effect_tabular = effect_risk_difference
  dat = data.frame(
    x = factor(rep(c("A", "B"), each=100)),
    by = factor(rep(c("Yes", "No", "Yes", "No"), c(30, 70, 60, 40)),
                levels=c("No", "Yes"))
  )
  x = crosstable(dat, x, by=by, effect=TRUE, effect_args=e_args)
  expect_match(x$effect[1], "0.30 [0.16 to 0.42]", fixed=TRUE)
})


test_that("Categorical effects use treatment contrasts", {
  x = factor(rep(c("A", "B", "C"), each=1000))
  by = factor(rep(c("Yes", "No", "Yes", "No", "Yes", "No"),
                  c(200, 800, 300, 700, 400, 600)), levels=c("No", "Yes"))

  withr::local_options(list(contrasts=c("contr.treatment", "contr.poly")))
  or_ref = effect_odds_ratio(x, by)$summary
  rr_ref = effect_relative_risk(x, by)$summary
  expect_equal(or_ref$name, c("B vs A", "C vs A"))
  expect_equal(rr_ref$name, or_ref$name)
  expect_equal(unname(or_ref$effect), c(12/7, 8/3), tolerance=1e-5)
  expect_equal(unname(rr_ref$effect), c(1.5, 2), tolerance=1e-5)

  x_custom = x
  contrasts(x_custom) = stats::contr.sum(3)
  withr::local_options(list(contrasts=c("contr.sum", "contr.poly")))

  for(xi in list(x, ordered(x), x_custom)){
    expect_equal(effect_odds_ratio(xi, by)$summary, or_ref)
    expect_equal(effect_relative_risk(xi, by)$summary, rr_ref)
  }

  x_unused = factor(x, levels=c("A", "B", "C", "D"))
  for(fun in list(effect_odds_ratio, effect_relative_risk, effect_risk_difference)){
    result = fun(x_unused, by)$summary
    expect_equal(result[1:2, ], fun(x, by)$summary)
    expect_equal(result$name[3], "D vs A")
    expect_true(is.na(result$effect[3]))
  }

  x = fct_rev(x)
  expect_equal(unname(effect_odds_ratio(x, by)$summary$effect),
               c(9/14, 3/8), tolerance=1e-5)
  expect_equal(unname(effect_relative_risk(x, by)$summary$effect),
               c(0.75, 0.5), tolerance=1e-5)
})

test_that("Categorical effects require observed reference levels and groups", {
  x = factor(rep(c("B", "C"), each=20), levels=c("A", "B", "C"))
  by = factor(rep(c("No", "Yes"), 20))
  for(fun in list(effect_odds_ratio, effect_relative_risk, effect_risk_difference)){
    expect_null(fun(x, by))
    expect_null(fun(c(x, factor("A", levels=levels(x))), c(by, NA)))
    expect_null(fun(factor(c("A", "A", "B", "B")), factor(c("No", "Yes", NA, NA))))
    expect_null(fun(factor(c("A", "B", NA, NA)), factor(c("No", "No", "Yes", "Yes"))))
  }
})


# Numeric variables -------------------------------------------------------

test_that("Effects: numeric variables", {
  e_args = crosstable_effect_args()

  #e_args$effect_summarize = diff_mean_auto (default)
  set.seed(1234)
  x=crosstable(mtcars3, disp, by=vs, effect=T, effect_args=e_args)
  expect_match(x$effect[1], "Difference in means (bootstrap CI)", fixed=TRUE)
  expect_match(x$effect[1], "190.34 [119.89 to 260.78]", fixed=TRUE)

  e_args$effect_summarize = diff_mean_student
  x=crosstable(mtcars3, disp, by=vs, effect=T, effect_args=e_args)
  expect_match(x$effect[1], "Difference in means (t-test CI)", fixed=TRUE)
  expect_match(x$effect[1], "190.34 [104.14 to 276.54]", fixed=TRUE)

  # mtcars3 %>% map(~if(is.numeric(.x)) try(test_normality(.x, mtcars2$vs)))
  x=crosstable(mtcars3, hp, by=vs, effect=T)
  expect_match(x$effect[1], "Difference in means (Welch CI)", fixed=TRUE)
  expect_match(x$effect[1], "102.00 [63.49 to 140.51]", fixed=TRUE)

  set.seed(1234)
  e_args$effect_summarize = diff_mean_boot
  x=crosstable(mtcars3, disp, by=vs, effect=T, effect_args=e_args)
  expect_match(x$effect[1], "Difference in means (bootstrap CI)", fixed=TRUE)
  expect_match(x$effect[1], "190.34 [119.89 to 260.78]", fixed=TRUE)

  set.seed(1234)
  e_args$effect_summarize = diff_median_boot
  x=crosstable(mtcars3, disp, by=vs, effect=T, effect_args=e_args)
  expect_match(x$effect[1], "Difference in medians (bootstrap CI)", fixed=TRUE)
  expect_match(x$effect[1], "208.90 [89.06 to 283.31]", fixed=TRUE)
})


# Survival variables ------------------------------------------------------

test_that("Effects: survival variables", {
  set.seed(1234)
  x=crosstable(mtcars3, surv, by=cyl6, effect=T)
  expect_match(x$effect[1], "Hazard ratio (Wald CI)", fixed=TRUE)
  expect_match(x$effect[1], "0.66 [0.08 to 5.41]", fixed=TRUE)

  crosstable(mtcars3, surv, by=am, effect=T) %>%
    expect_warning(class="crosstable_effect_warning")
})


# Survival variables ------------------------------------------------------

test_that("Effects: missing variables", {
  set.seed(1234)
  mtcars3$x = ifelse(is.na(mtcars3$vs), "missing", paste0("cyl", mtcars3$cyl))

  x = crosstable(mtcars3, x, by=vs, effect=T) %>%
    expect_warning2(class="crosstable_effect_warning")

  expect_match(attr(x, "object")$effect[1], "Odds ratio [95% profile likelihood CI]", fixed=TRUE)
  expect_match(attr(x, "object")$effect[1], "missing vs cyl4", fixed=TRUE)
})


# Warnings/Errors ---------------------------------------------------------


test_that("Effects Warnings", {
  set.seed(1234)

  crosstable(mtcars3, cyl, by=c(am, vs), effect=T) %>%
    expect_warning(class="crosstable_multiby_effect_warning")

  crosstable(mtcars3, c(am, vs), by=cyl, effect=T) %>%
    expect_warning(class="crosstable_effect_2groups_warning") #3 groups
  crosstable(mtcars3, c(am, vs), by=dummy, effect=T) %>%
    expect_warning(class="crosstable_effect_2groups_warning") #1 group

  conditions = crosstable(mtcars3, by=vs, times=c(0,100,200,400), effect=TRUE) %>%
    condition_overview()

  classes = conditions$class %>% str_remove("/.*")

  expect_true("crosstable_effect_warning" %in% classes)
  expect_true("crosstable_effect_other_warning" %in% classes)

  expect_true(all(classes %in% c(
    "crosstable_effect_warning",
    "crosstable_effect_error_warning",
    "crosstable_effect_other_warning",
    "crosstable_all_na_warning"
  )))
})



test_that("Bootstrap effects retain the estimate when a group is a singleton", {
  x = c(42, NA, 1, 3)
  by = factor(c("A", "A", "B", "B"), levels=c("A", "B", "C"))
  for(fun in list(diff_mean_auto, diff_mean_boot, diff_median_boot)){
    result = fun(x, by)
    expect_equal(result$summary$effect, -40)
    expect_true(all(is.na(c(result$summary$ci_inf, result$summary$ci_sup))))
    expect_false(grepl("CI error", display_effect(result), fixed=TRUE))
    expect_null(fun(c(NA_real_, NA, 1, 3), by))
  }
})

test_that("Mean confidence intervals require two non-missing observations", {
  for(x in list(42, c(42, NA_real_), c(NA_real_, NA_real_))){
    for(B in c(0, 10)){
      expect_true(all(is.na(confint_numeric(x, B=B))))
    }
  }
})
