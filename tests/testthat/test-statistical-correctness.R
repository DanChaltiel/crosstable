test_that("Risk differences use independent proportions and Newcombe-Wilson CIs", {
  x = factor(rep(c("A", "B", "C"), each=100))
  by = factor(rep(c("Yes", "No", "Yes", "No", "Yes", "No"),
                  c(30, 70, 60, 40, 10, 90)), levels=c("No", "Yes"))

  rd = effect_risk_difference(x, by)
  expect_equal(unname(rd$summary$effect), c(0.3, -0.2))
  expect_equal(unname(rd$summary$ci_inf[1]), 0.1629217857211363, tolerance=1e-8)
  expect_equal(unname(rd$summary$ci_sup[1]), 0.4215623927796878, tolerance=1e-8)
  expect_match(rd$effect.type, "95% Newcombe-Wilson CI", fixed=TRUE)

  rd80 = effect_risk_difference(x, by, conf_level=0.8)
  expect_equal(rd80$summary$effect, rd$summary$effect)
  expect_true(all(rd80$summary$ci_inf > rd$summary$ci_inf))
  expect_true(all(rd80$summary$ci_sup < rd$summary$ci_sup))
  expect_equal(unname(effect_risk_difference(x, forcats::fct_rev(by))$summary$effect),
               unname(-rd$summary$effect))
  x_na = factor(c(as.character(x), "B", NA), levels=levels(x))
  by_na = factor(c(as.character(by), NA, "Yes"), levels=levels(by))
  expect_equal(effect_risk_difference(x_na, by_na)$summary, rd$summary)

  x = factor(rep(c("A", "B"), each=10))
  by = factor(rep(c("No", "Yes"), each=10), levels=c("No", "Yes"))
  rd = effect_risk_difference(x, by)
  expect_equal(unname(rd$summary$effect), 1)
  expect_equal(unname(rd$summary$ci_inf), 0.6075093504305242, tolerance=1e-8)
  expect_equal(unname(rd$summary$ci_sup), 1)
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
