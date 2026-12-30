test_that("Newcombe-Wilson helper returns named confidence limits", {
  tab = matrix(c(70, 30, 40, 60), nrow=2)
  ci = confint_newcombe(tab)
  expect_equal(unname(ci), c(0.1629217857, 0.4215623928), tolerance=1e-8)
  expect_identical(names(ci), names(confint_numeric(1:5)))

  ci80 = confint_newcombe(tab, level=0.8)
  expect_equal(unname(ci80), c(0.2112544755, 0.3819693688), tolerance=1e-8)
  expect_identical(names(ci80), names(confint_numeric(1:5, level=0.8)))
  expect_equal(unname(confint_newcombe(tab[, 2:1])), -rev(unname(ci)))
  expect_equal(unname(confint_newcombe(matrix(c(10, 0, 0, 10), nrow=2))),
               c(0.6075093504, 1), tolerance=1e-8)

  tab[, 2] = 0
  expect_identical(unname(confint_newcombe(tab)), c(NA_real_, NA_real_))
})

test_that("Risk differences use independent proportions and Newcombe-Wilson CIs", {
  x = factor(rep(c("A", "B", "C"), each=100))
  by = factor(rep(c("Yes", "No", "Yes", "No", "Yes", "No"),
                  c(30, 70, 60, 40, 10, 90)), levels=c("No", "Yes"))

  expect_effect_summary = function(result, effect, ci_inf, ci_sup){
    expect_equal(unname(result$summary$effect), effect, tolerance=1e-8)
    expect_equal(unname(result$summary$ci_inf), ci_inf, tolerance=1e-8)
    expect_equal(unname(result$summary$ci_sup), ci_sup, tolerance=1e-8)
  }

  # Reference values from statsmodels.stats.proportion.confint_proportions_2indep
  # with method="newcomb", compare="diff" and alpha=0.05 or 0.20.
  rd = effect_risk_difference(x, by)
  expect_effect_summary(rd, c(0.3, -0.2),
                        c(0.1629217857, -0.3057892906),
                        c(0.4215623928, -0.0900020907))
  expect_match(rd$effect.type, "95% Newcombe-Wilson CI", fixed=TRUE)

  rd80 = effect_risk_difference(x, by, conf_level=0.8)
  expect_effect_summary(rd80, c(0.3, -0.2),
                        c(0.2112544755, -0.2694912976),
                        c(0.3819693688, -0.1287620065))
  expect_match(rd80$effect.type, "80% Newcombe-Wilson CI", fixed=TRUE)
  expect_equal(unname(effect_risk_difference(x, forcats::fct_rev(by))$summary$effect),
               unname(-rd$summary$effect))
  x_na = factor(c(as.character(x), "B", NA), levels=levels(x))
  by_na = factor(c(as.character(by), NA, "Yes"), levels=levels(by))
  expect_equal(effect_risk_difference(x_na, by_na)$summary, rd$summary)

  x = factor(rep(c("A", "B"), each=10))
  by = factor(rep(c("No", "Yes"), each=10), levels=c("No", "Yes"))
  rd = effect_risk_difference(x, by)
  expect_effect_summary(rd, 1, 0.6075093504, 1)
})

test_that("Mean differences respect the requested confidence level", {
  by = factor(rep(c("A", "B"), each=10))
  for(scale in c(1, 10)){
    a = 1:10
    b = 3 + scale * (1:10)
    x = c(a, b)
    equal = scale==1
    expect_identical(stats::bartlett.test(x, by)$p.value > 0.05, equal)
    for(level in c(0.8, 0.95, 0.99)){
      actual = diff_mean_student(x, by, conf_level=level)$summary
      expected = stats::t.test(b, a, var.equal=equal, conf.level=level)
      expect_equal(unname(actual$effect), mean(b)-mean(a))
      expect_equal(unname(c(actual$ci_inf, actual$ci_sup)), as.numeric(expected$conf.int))
    }
  }
})

test_that("Cox effects respect the requested confidence level", {
  skip_if_not_installed("survival")
  x = with(survival::lung, survival::Surv(time, status==2))
  by = factor(survival::lung$sex)
  mod = survival::coxph(x ~ by)
  for(level in c(0.8, 0.95, 0.99)){
    actual = effect_survival_coxph(x, by, conf_level=level)$summary
    expected = exp(stats::confint(mod, level=level))
    expect_equal(unname(actual$effect), unname(exp(stats::coef(mod))))
    expect_equal(unname(c(actual$ci_inf, actual$ci_sup)), as.numeric(expected))
  }
})

test_that("GLM effects label profile likelihood confidence intervals correctly", {
  x = factor(rep(c("A", "B"), each=100))
  by = factor(rep(c("Yes", "No", "Yes", "No"), c(30, 70, 60, 40)),
              levels=c("No", "Yes"))
  for(fun in list(effect_odds_ratio, effect_relative_risk)){
    result = fun(x, by)
    expect_match(result$effect.type, "95% profile likelihood CI", fixed=TRUE)
  }
})

test_that("Missing observations do not narrow analytical mean confidence intervals", {
  x = 1:5
  for(level in c(0.8, 0.95, 0.99)){
    expected = mean(x) + c(-1, 1) * stats::qnorm((1+level)/2) *
      stats::sd(x) / sqrt(length(x))
    expect_equal(unname(confint_numeric(x, level=level)), expected)
    expect_equal(confint_numeric(c(x, NA, NA), level=level),
                 confint_numeric(x, level=level))
    expect_equal(meanCI(c(x, NA, NA), level=level), meanCI(x, level=level))
  }
})

test_that("Date and datetime standard deviations use correct units", {
  x = as.POSIXct("2026-01-01", tz="UTC") + c(0, 10, 20)
  expect_equal(sd_date(x), list(value=10, unit="seconds"))
  expect_equal(sd_date(x, "minutes")$value, 1/6)
  expect_equal(sd_date(x[1] + c(0, 60, 120)), list(value=1, unit="minutes"))
  expect_equal(sd_date(rep(x[1], 3)), list(value=0, unit="seconds"))
  expect_equal(sd_date(x[1] + c(0, 0.25, 0.5)), list(value=0.25, unit="seconds"))
  expect_true(is.na(sd_date(x[1])$value))
  expect_true(is.na(sd_date(x[NA_integer_])$value))
  expect_equal(sd_date(c(x, NA)), sd_date(x))
  expect_true(is.na(sd_date(c(x, NA), na.rm=FALSE)$value))
  expect_match(meansd(c(x, NA), na.rm=FALSE), "(NA)", fixed=TRUE)
  expect_match(meansd(x), "(10.00 seconds)", fixed=TRUE)

  d = as.Date("2026-01-01") + 0:2
  expect_equal(sd_date(d), list(value=1, unit="days"))
  expect_equal(sd_date(d, "seconds")$value, 86400)
})

test_that("Analytical mean confidence intervals preserve date and datetime units", {
  offsets = c(0, 10, 20)
  expected = mean(offsets) + c(-1, 1) * qnorm(0.975) * sd(offsets) / sqrt(3)
  for(origin in list(as.Date("2026-01-01"), as.POSIXct("2026-01-01", tz="UTC"))){
    x = origin + offsets
    actual = as.numeric(confint_numeric(x)) - as.numeric(origin)
    expect_equal(actual, expected, tolerance=1e-7)
  }
})
