

test_that("Statistical Tests", {
    # testthat::skip_on_cran()
    set.seed(0)
    dummy_data = tibble(x_norm=rnorm(50,0,20), x_exp=rexp(50,60), y=rnorm(50,0,20), tmt2=rep(c("A","B"), 25), tmt3=LETTERS[1:3][sample(3,50,replace=TRUE)])

    ##CATEGORICAL

    # Fisher
    x=crosstable(mtcars3, cyl, by=vs, test=T)
    expect_equal(x$test[1], "p value: 0.0001 \n(Fisher's Exact Test for Count Data)")
    # Chi Square
    x=crosstable(iris, I(Species == "versicolor")~I(Species == "setosa"), test=T)
    expect_equal(x$test[1], "p value: <0.0001 \n(Pearson's Chi-squared test)")


    ##NUMERIC

    # wilcox (exact=F)
    # an exact p-value is computed if the samples contain less than 50 finite values and there are no ties. Otherwise, a normal approximation is used.
    # Starting at R 4.6, exact pvalues are possible with ties
    if(getRversion() >= "4.6") {
        x=crosstable(mtcars3, disp, by=vs, test=T)
        expect_equal(x$test[1], "p value: <0.0001 \n(Wilcoxon rank sum exact test)")
    } else {
        x=crosstable(mtcars3, disp, by=vs, test=T)
        expect_equal(x$test[1], "p value: 0.0002 \n(Wilcoxon rank sum test)")
    }
    # wilcox (exact=T)
    # after 4.0, exact is in the test label
    if(getRversion() > "4.0") {
        x=crosstable(dummy_data, x_exp, by=tmt2, test=T)
        expect_equal(x$test[1], "p value: 0.4185 \n(Wilcoxon rank sum exact test)")
    } else {
        x=crosstable(dummy_data, x_exp, by=tmt2, test=T)
        expect_equal(x$test[1], "p value: 0.4185 \n(Wilcoxon rank sum test)")
    }
    # t.equalvar
    x = crosstable(mtcars3, mpg, by=vs, test=T)
    expect_equal(x$test[1], "p value: <0.0001 \n(Two Sample t-test)")
    # t.unequalvar
    x=crosstable(mtcars3, hp, by=vs, test=T)
    expect_equal(x$test[1], "p value: <0.0001 \n(Welch Two Sample t-test)")
    # a.unequalvar
    x=crosstable(mtcars3, mpg, by=cyl, test=T)
    expect_equal(x$test[1], "p value: <0.0001 \n(One-way analysis of means (not assuming equal variances))")
    # a.equalvar
    x=crosstable(dummy_data, x_norm, by=tmt3, test=T)
    expect_equal(x$test[1], "p value: 0.1626 \n(One-way analysis of means)")
    # kruskal
    x=crosstable(mtcars3, drat, by=cyl, test=T)
    expect_equal(x$test[1], "p value: 0.0017 \n(Kruskal-Wallis rank sum test)")


    ##CORRELATION

    #Pearson
    x=crosstable(mtcars3, mpg, by=disp, cor_method="pearson", test=T)
    expect_equal(x$test[1], "p value: <0.0001 \n(Pearson's product-moment correlation)")
    #Kendall with ties
    x=crosstable(mtcars3, mpg, by=disp, cor_method="kendall", test=T)
    expect_equal(x$test[1], "p value: <0.0001 \n(Kendall's rank correlation tau, normal approximation)")
    #Kendall with a large sample
    x=crosstable(iris, Petal.Length, by=Sepal.Length, cor_method="kendall", test=T)
    expect_equal(x$test[1], "p value: <0.0001 \n(Kendall's rank correlation tau, normal approximation)")
    #Spearman with ties
    x=crosstable(mtcars3, mpg, by=disp, cor_method="spearman", test=T)
    expect_equal(x$test[1], "p value: <0.0001 \n(Spearman's rank correlation rho, t approximation)")
    #Spearman without ties
    x=crosstable(dummy_data, x_exp, by=y, cor_method="spearman", test=T)
    expect_equal(x$test[1], "p value: 0.1860 \n(Spearman's rank correlation rho, Edgeworth approximation)")


    ##SURVIVAL

    #Logrank
    x=crosstable(mtcars3, surv, by=am, test=T)
    expect_equal(x$test[1], "p value: <0.0001 \n(Logrank test)")
})



test_that("Correlation tests agree with cor.test", {
  x = 1:12
  y = c(3, 1, 2, 5, 4, 8, 6, 12, 9, 7, 11, 10)
  for(level in c(0.8, 0.95)){
    expected = cor.test(x, y, conf.level=level)
    actual = test_correlation_auto(x, y, "pearson", conf_level=level)
    expect_equal(actual$conf.int, expected$conf.int)
  }
  cases = tibble(
    method = c(rep("kendall", 3), rep("spearman", 5)),
    n = c(49, 50, 8, 9, 10, 1290, 1291, 8),
    ties = c(FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, TRUE),
    suffix = c("exact test", "normal approximation", "normal approximation",
               "exact test", "Edgeworth approximation", "Edgeworth approximation",
               "t approximation", "t approximation")
  )
  for(i in seq_len(nrow(cases))){
    n = cases$n[i]
    method = cases$method[i]
    xx = seq_len(n)
    yy = c(seq(2, n, by=2), seq(1, n, by=2))
    if(cases$ties[i]) yy[1] = yy[2]
    # Incomplete pairs must not change the sample size or introduce ties.
    xx = c(xx, 1, NA)
    yy = c(yy, NA, 1)
    expected = suppressWarnings(cor.test(xx, yy, method=method))
    actual = test_correlation_auto(xx, yy, method)
    expect_equal(actual$estimate, expected$estimate)
    expect_equal(actual$p.value, expected$p.value)
    expect_equal(actual$method, paste(expected$method, cases$suffix[i], sep=", "))
  }
})


test_that("Correlation display respects confidence levels and test options", {
  x = 1:12
  y = c(3, 1, 2, 5, 4, 8, 6, 12, 9, 7, 11, 10)
  args = crosstable_test_args(
    test_correlation=function(x, by, method){
      test_correlation_auto(x, by, method, conf_level=0.8)
    }, plim=2, show_method=FALSE
  )
  expected = cor.test(x, y, conf.level=0.8)
  result = summarize_numeric_numeric(x, y, "pearson", 3, TRUE, args)
  ci = round(expected$conf.int, 3)
  r = round(expected$estimate, 3)
  expect_equal(result$value, as.character(glue::glue("{r} \n80%CI [{ci[1]};{ci[2]}]")))
  expect_equal(result$test, display_test(expected, digits=2, method=FALSE))

  args$test_correlation = function(x, by, method){
    ct = cor.test(x, by, method=method)
    attr(ct$conf.int, "conf.level") = NULL
    ct
  }
  result = summarize_numeric_numeric(x, y, "pearson", 3, FALSE, args)
  expect_match(result$value, "\nCI [", fixed=TRUE)
})


test_that("Linear contrasts test)", {
  skip_on_cran()
  skip_on_ci()
    my_test_args=crosstable_test_args()
    my_test_args$test_summarize = test_summarize_linear_contrasts
    x=iris %>%
        mutate(Petal.Width.qt = paste0("Q", ntile(Petal.Width, 5)) %>% ordered()) %>%
        crosstable(Petal.Length ~ Petal.Width.qt, test=TRUE, test_args = my_test_args)
    expect_equal(x$test[1], "p value: <0.0001 \n(Contrast test for linear trend)")
    expect_equal(dim(x), c(4,9))
    expect_equal(sum(is.na(x)), 0)
})

test_that("'Test' can be a variable name", {
    x=crosstable(mtcars3, test, by=vs, test=TRUE)
    expect_equal(x$.id[1], "test")
    expect_equal(dim(x), c(2,7))
})


test_that("Testing everything", {
    set.seed(1234)
    x = crosstable(mtcars3, c(disp,hp,am,surv), by=vs, margin="all", total="both",
                   times=c(70,100,200,400), followup=TRUE, num_digits=0, percent_digits=0,
                   test=TRUE, effect=TRUE)
        # expect_warning(class="crosstable_effect_warning")
  
    if (getRversion() >= "4.6") {
      valR4.5 = "p value: 0.0002 \n(Wilcoxon rank sum test)"
      valR4.6 = "p value: <0.0001 \n(Wilcoxon rank sum exact test)"
      if (unique(x$test[1:4]) != valR4.6) {
        stop("Error in wilcoxon exact test in R>4.6")
      }
      x$test[1:4] = valR4.5
    }
    ft = as_flextable(x)
  
    expect_snapshot(as.data.frame(x), transform = normalize_str_snapshot)
    expect_snapshot(ft, transform = normalize_str_snapshot)
})



test_that("Auto-testing is bad and you should feel bad.", {
    rlang::local_options(crosstable_verbosity_autotesting="verbose")
    expect_warning(crosstable(mtcars2, disp, by=vs, funs=mean, test=T),
                   class="crosstable_autotesting_warning")
})

# snapshot_review('1-tests')


test_that("Automatic numeric tests handle missing and constant groups", {
  x = c(1, 2, 3, 5, 6, 8)
  g = factor(rep(c("A", "B"), each=3), levels=c("A", "B", "C"))
  expect_equal(test_summarize_auto(x, g), test_summarize_auto(x, fct_drop(g)))
  expect_null(test_summarize_auto(c(x, NA_real_), factor(c(as.character(g), "C")))$p.value)
  expect_null(test_summarize_auto(rep(1, 6), g)$p.value)
  expect_equal(unname(test_normality(c(1, 1, 1, NA, 2, 3, 4, 5), rep(c("A", "B"), each=4))[1]), 0)

  x = c(1:5, rep(NA_real_, 50), 1:55)
  g = rep(c("A", "B"), each=55)
  expect_equal(unname(test_normality(x, g)[1]), shapiro.test(1:5)$p.value)
})
