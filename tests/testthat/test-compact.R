

# Method checks -----------------------------------------------------------

test_that("Compact method OK with data.frame", {
    df=iris[c(1:5,51:55,101:105),]
    expect_silent(ct_compact(df, name_from="Species", name_to="Petal.Length", rtn_flextable=TRUE))

    x=sloop::s3_dispatch(ct_compact(df, name_from="Species"))
    expect_true("ct_compact.data.frame" %in% x$method)

    expect_snapshot({
      ct_compact(df, name_from="Species")
      ct_compact(df, name_from="Species", name_to="Petal.Length")
      df$Species2 = substr(df$Species, 1, 1)
      ct_compact(df, name_from="Species", name_to="Petal.Length", wrap_cols="Species2")
    })
})

test_that("Compact method OK with crosstable", {
    ct=crosstable(mtcars2, disp+hp+cyl+am~vs)
    expect_snapshot({
      ct_compact(ct)
      ct_compact(ct, name_from=".id")
    })

    x=sloop::s3_dispatch(ct_compact(ct))
    expect_true("ct_compact.crosstable" %in% x$method)
})


test_that("Compacting inside or outside as_flextable.crosstable gives the same result", {
    rlang::local_options(tidyselect_verbosity = "quiet")
    ct1 = crosstable(esoph, by="tobgp", test = TRUE) %>% suppressWarnings() %>% ct_compact()
    expect_equal(dim(ct1), c(22, 7))
    expect_s3_class(ct1, c("data.frame", "crosstable", "compacted_crosstable"))

    ct2 = crosstable(esoph, by="tobgp", test = TRUE)
    expect_identical(as_flextable(ct1), as_flextable(ct2, compact=TRUE))
})


test_that("Compact and collapse", {
  local_reproducible_output(width=150)

  x = mtcars2 %>%
    mutate(
      am = fct_recode(am, "Yes"="manual", "No"="auto"),
      mpg20 = factor(mpg>20, labels=c("Non", "Oui"))
    ) %>%
    apply_labels(am="Manual transmission", mpg20="mpg > 20") %>%
    crosstable(c(mpg, am, hp, mpg20), by=vs, effect=T) %>%
    mutate(effect=str_remove_all(effect, "[\\d\\.]{3,}.*"))

  expect_snapshot({
    ct_compact(x) %>% as.data.frame()
    ct_compact(x, collapse=c("Yes", "Oui")) %>% as.data.frame()
  })

})

test_that("Compact and collapse with single level (#122)", {
  df_true = tibble(x = rep(TRUE, 10))
  ft_true = df_true %>% crosstable() %>% as_flextable(compact = TRUE, collapse = TRUE)
  expect_equal(ft_true$body$dataset$variable, "x")
  expect_equal(ft_true$body$dataset$value, "10 (100%)")

  df_false = tibble(x = rep(FALSE, 10))
  ft_false = df_false %>% crosstable() %>% as_flextable(compact = TRUE, collapse = TRUE)
  expect_equal(ft_false$body$dataset$variable, c("x", "FALSE"))
  expect_equal(ft_false$body$dataset$value, c(NA, "10 (100%)"))

  df_label = tibble(x = rep(TRUE, 10)) %>% apply_labels(x = "TRUE")
  ft_label = df_label %>% crosstable() %>% as_flextable(compact = TRUE, collapse = TRUE)
  expect_equal(ft_label$body$dataset$variable, "TRUE")
  expect_equal(ft_label$body$dataset$value, "10 (100%)")
})

test_that("Compact method OK with as_flextable()", {

  ct = mtcars2 %>%
    apply_labels(am="Engine") %>%
    crosstable(c(am, vs))

  ft1 = ct %>% af(compact=FALSE)
  expect_setequal(ft1$body$dataset$.id, c("am", "vs"))
  expect_setequal(ft1$body$dataset$label, "Engine")
  expect_equal(ft1$body$dataset$variable, c("auto", "manual", "straight", "vshaped"))
  expect_equal(as.character(ft1$header$dataset), c("label", "variable", "value"))

  ft2 = ct %>% af(compact=TRUE)
  expect_null(ft2$body$dataset$label)
  expect_equal(ft2$body$dataset$variable,
               c("Engine", "auto", "manual", "Engine", "straight", "vshaped"))
  expect_equal(as.character(ft2$header$dataset), c("variable", "value"))

})



# Misc flextable ----------------------------------------------------------


test_that("Flextable: by_header", {
    rlang::local_options(tidyselect_verbosity = "quiet")
    ct = crosstable(esoph, by="tobgp")
    ft=ct %>% as_flextable(by_header="blabla")

    expect_setequal(ft$header$dataset[1,3:5], "blabla")
})

test_that("Flextable: show_test_name", {
    ct = crosstable(esoph, by="tobgp", test = TRUE)
    ft1=ct %>% as_flextable(show_test_name=TRUE) #default
    expect_match(ft1$body$dataset$test[1], "\\n")
    ft2=ct %>% as_flextable(show_test_name=FALSE)
    expect_match(ft2$body$dataset$test[1], ".*?\\d+(\\.\\d+)?\\s+$")
})

test_that("Flextable: keepid", {
    ct = crosstable(esoph, by="tobgp", test = TRUE)
    ft1=ct %>% as_flextable(keep_id=FALSE) #default
    ft2=ct %>% as_flextable(keep_id=TRUE)
    expect_false(".id" %in% ft1$body$col_keys)
    expect_true(".id" %in% ft2$body$col_keys)
})
