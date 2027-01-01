

# Method checks -----------------------------------------------------------

test_that("Compact method OK with data.frame", {
    df=iris[c(1:5,51:55,101:105),]
    lifecycle::expect_deprecated(
      ct_compact(df, name_from="Species", name_to="Petal.Length", 
                 rtn_flextable=TRUE)
    )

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


test_that("Collapse handles constant logical variables (#122)", {
  d = tibble(mixed = rep(c(FALSE, TRUE), 5),
             all_true = rep(TRUE, 10), all_false = rep(FALSE, 10))
  ct = crosstable(d, percent_pattern = "{n}")
  expect_equal(ct_compact(ct, collapse = TRUE)$value, c("5", "10", "0"))
  expect_equal(ct_compact(ct, collapse = TRUE)$variable, names(d))

  ct = crosstable(d, drop_levels = TRUE, percent_pattern = "{n}")
  expect_equal(ct_compact(ct, collapse = TRUE)$variable,
               c("mixed", "all_true", "all_false", "FALSE"))

  ct = crosstable(d, all_false, percent_pattern = "{n}/{n_col}")
  expect_equal(ct_compact(ct, collapse = TRUE)$value, "0/10")

  ft = crosstable(d, all_false) %>% as_flextable(compact = TRUE, collapse = TRUE)
  expect_equal(ft$body$dataset$variable, "all_false")
  expect_equal(ft$body$dataset$value, "0 (0%)")
})

test_that("Collapse supports single matching levels without matching headers", {
  d = tibble(x = rep("Yes", 10), y = rep("No", 10),
             z = rep(c("Yes", "No"), 5)) %>%
    apply_labels(x = "Yes", z = "Yes")
  ct = crosstable(d, percent_pattern = "{n}")
  out = ct_compact(ct, collapse = "Yes")
  expect_equal(out$variable, c("Yes", "y", "No", "Yes"))
  expect_equal(out$value, c("10", NA_character_, "10", "5"))
})

test_that("Collapse preserves missing-value rows", {
  d = tibble(x = c(rep(TRUE, 8), NA, NA), y = rep(TRUE, 10))
  ct = crosstable(d, percent_pattern = "{n}")
  out = ct_compact(ct, collapse = TRUE)
  expect_equal(out$variable, c("x", "FALSE", "TRUE", "NA", "y"))
  expect_equal(out$value, c(NA_character_, "0", "8", "2", "10"))

  ct = crosstable(d, showNA = FALSE, percent_pattern = "{n}")
  expect_equal(ct_compact(ct, collapse = TRUE)$value, c("8", "10"))

  ct = crosstable(d, x, drop_levels = TRUE)
  expect_equal(ct_compact(ct, collapse = TRUE)$variable, c("x", "TRUE", "NA"))
})

test_that("Collapse rejects crosstables with total rows", {
  d = tibble(x = rep(TRUE, 10), arm = rep(c("A", "B"), each = 5))
  ct = crosstable(d, x, total = "column")
  expect_error(ct_compact(ct, collapse = TRUE),
               class = "crosstable_collapse_total_error")
  expect_equal(ct_compact(ct)$variable, c("x", "FALSE", "TRUE", "Total"))
  expect_equal(ct_compact(ct, collapse = FALSE)$variable,
               c("x", "FALSE", "TRUE", "Total"))

  ct = crosstable(d, x, by = arm, total = "both")
  expect_error(as_flextable(ct, compact = TRUE, collapse = TRUE),
               class = "crosstable_collapse_total_error")
})

test_that("Collapse distinguishes generic levels from missing-value conventions", {
  df = tibble(label = rep(c("A", "B", "C", "D"), each = 2),
              variable = c("Yes", "Total", "Yes", "NA", "Yes", NA, "Yes", "Missing"),
              value = seq_len(8))
  out = ct_compact(df, name_from = "label", collapse = "Yes")
  expect_equal(out$variable, c("A", "B", "C", "Yes", NA, "D"))
  expect_equal(out$value, c(1, 3, NA_real_, 5, 6, 7))

  out = ct_compact(df, name_from = "label", collapse = "Yes",
                   na_values = c(NA, "NA", "Missing"))
  expect_equal(out$variable, c("A", "B", "Yes", "NA", "C", "Yes", NA,
                               "D", "Yes", "Missing"))

  ct = crosstable(tibble(x = rep(c("Yes", "Total"), 5)), percent_pattern = "{n}")
  expect_equal(ct_compact(ct, collapse = "Yes")$value, "5")
})

test_that("Collapse handles numeric header labels", {
  df = tibble(id = c(1, 1, 2), label = c(10, 10, 20),
              variable = c(0, 1, 0), value = c(6, 4, 10))
  out = ct_compact(df, name_from = "label", id_from = "id", collapse = 1)
  expect_equal(out$variable, c("10", "20", "0"))
  expect_equal(out$value, c(4, NA_real_, 10))
})

test_that("Collapse rejects multiple candidates within the same group", {
  d = tibble(x = rep(c("Yes", "Oui", "No"), 2),
             y = rep(c("Yes", "No"), 3), z = rep(c("Oui", "Non"), 3))
  ct = crosstable(d, y:z, percent_pattern = "{n}")
  expect_equal(ct_compact(ct, collapse = c("Yes", "Oui"))$value, c("3", "3"))
  ct = crosstable(d, x)
  expect_equal(ct_compact(ct, collapse = "Yes")$variable, c("x", "No", "Oui", "Yes"))
  expect_error(ct_compact(ct, collapse = c("Yes", "Oui")),
               class = "crosstable_collapse_ambiguous_error")
})

test_that("Collapse respects declared factor levels and wrapped statistics", {
  d = tibble(x = factor(rep("No", 10), levels = c("No", "Yes")))
  ct = crosstable(d, percent_pattern = "{n}")
  expect_equal(ct_compact(ct, collapse = "Yes")$value, "0")
  ct = crosstable(d, drop_levels = TRUE)
  expect_equal(ct_compact(ct, collapse = "Yes")$variable, c("x", "No"))

  df = tibble(id = c("x", "x", "y"), label = c("X", "X", "Y"),
              variable = c("No", "Yes", "Other"), value = c("6", "4", "10"),
              test = c("p", NA, "q"), effect = c("e", NA, "f"))
  out = ct_compact(df, name_from = "label", id_from = "id",
                   collapse = "Yes", wrap_cols = c("test", "effect"))
  expect_equal(out$variable, c("X", "Y", "Other"))
  expect_equal(out$value, c("4", NA_character_, "10"))
  expect_equal(out$test, c("p", "q", NA_character_))
  expect_equal(out$effect, c("e", "f", NA_character_))
})

test_that("Collapse preserves stratified counts and zero cells", {
  d = tibble(arm = rep(c("Control", "Treatment"), each = 5),
             x = rep(c(FALSE, TRUE), each = 5),
             y = rep(FALSE, 10))
  ct = crosstable(d, x:y, by = arm, total = "row", percent_pattern = "{n}")
  out = ct_compact(ct, collapse = TRUE)
  expect_equal(out$Control, c("0", "0"))
  expect_equal(out$Treatment, c("5", "0"))
  expect_equal(nrow(out), 2)
  expect_true("Total" %in% names(out))

  ct = crosstable(d[d$arm == "Control", ], x, percent_pattern = "{n}")
  expect_equal(ct_compact(ct, collapse = TRUE)$value, "0")

  expect_null(test_tabular_auto(factor(d$y, levels = c(FALSE, TRUE)), d$arm)$p.value)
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

test_that("Compacting preserves columns named gp and added", {
  df = tibble(label=c("A", "A"), variable=c("No", "Yes"),
              gp=c(1, 2), added=c(3, 4),
              .ct_added=c(5, 6), .ct_added.1=c(7, 8))

  out = ct_compact(df, name_from="label")
  expect_identical(names(out), names(df))
  expect_equal(out$gp, c(NA_real_, 1, 2))
  expect_equal(out$added, c(NA_real_, 3, 4))
  expect_equal(out$.ct_added, c(NA_real_, 5, 6))
  expect_equal(out$.ct_added.1, c(NA_real_, 7, 8))

  out = ct_compact(df, name_from="label", collapse="Yes")
  expect_equal(out, df[2, ] %>% mutate(variable="A"))
})
