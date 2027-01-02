test_that("literal and missing NA groups are distinct in all summaries", {
  df = tibble(
    g = rep(c("A", "NA", NA), each=3),
    cat = rep(c("Yes", "No", "Yes"), 3),
    num = 1:9,
    surv = survival::Surv(1:9, rep(c(1, 0, 1), 3))
  )

  for(mode in c("ifany", "always")){
    ct = crosstable(df, -g, by=g, times=c(1, 5), funs=mean,
                    percent_pattern="{n}", total=TRUE, showNA=mode)
    cols = c("A", '"NA"', "NA")
    expect_identical(names(ct), c(".id", "label", "variable", cols, "Total"))
    expect_equal(as.numeric(unlist(ct[ct$.id=="num", cols])), c(2, 5, 8))
    expect_equal(as.numeric(unlist(ct[ct$.id=="surv" & ct$variable=="Median survival", cols])),
                 c(3, 6, 9))
    expect_equal(as.numeric(unlist(ct[ct$.id=="cat" & ct$variable=="Yes", cols])),
                 rep(2, 3))
    expect_equal(as.integer(attr(ct, "by_table")[cols]), rep(3, 3))
  }

  ft = as_flextable(ct, compact=FALSE, header_show_n=TRUE, autofit=FALSE)
  expect_true('"NA" (N=3)' %in% ft$header$dataset[['"NA"']])
  expect_true("NA (N=3)" %in% ft$header$dataset[["NA"]])

  ct = crosstable(df, -g, by=g, times=1, funs=mean, showNA="no")
  expect_false('"NA"' %in% names(ct))
  expect_equal(as.numeric(ct[["NA"]][ct$.id=="num"]), 5)

  df = df[!is.na(df$g), ]
  ct = crosstable(df, -g, by=g, times=1, funs=mean, showNA="always")
  expect_equal(as.numeric(ct[['"NA"']][ct$.id=="num"]), 5)
  expect_true(all(ct[["NA"]][ct$.id %in% c("num", "surv")]=="no NA"))
  expect_equal(as.integer(attr(ct, "by_table")["NA"]), 0)

  ct = crosstable(df, num, by=g, funs=mean, showNA="ifany")
  expect_equal(as.numeric(ct[["NA"]]), 5)
  expect_false('"NA"' %in% names(ct))
})

test_that("reserved grouping names are quoted without merging or reordering factor levels", {
  lv = c("test", "effect", "Total", ".id", "label",
         "variable", "value", "gp", "added", "ordinary")
  df = tibble(g=factor(rep(lv, each=2), levels=lv),
              cat=rep(c("a", "b"), length(lv)), num=seq_len(2*length(lv)),
              surv=survival::Surv(seq_len(2*length(lv)), rep(1, 2*length(lv))))
  expected = c('"test"', '"effect"', '"Total"', '".id"', '"label"',
               '"variable"', '"value"', "gp", "added", "ordinary")
  ct = crosstable(df, -g, by=g, times=1, funs=mean, total=TRUE)
  expect_identical(names(ct), c(".id", "label", "variable", expected, "Total"))
  expect_identical(attr(ct, "by_levels")$g, expected)
  expect_equal(as.integer(attr(ct, "by_table")[expected]), rep(2, length(lv)))
  expect_equal(as.numeric(unlist(ct[ct$.id=="num", expected])),
               seq(1.5, by=2, length.out=length(lv)))
  expect_equal(as.numeric(unlist(ct[ct$.id=="surv" & ct$variable=="Median survival", expected])),
               seq(1.5, by=2, length.out=length(lv)))
  compact = ct_compact(ct)
  expect_true(all(expected %in% names(compact)))
  expect_identical(compact$gp[!is.na(compact$gp)], ct$gp[!is.na(ct$gp)])
  expect_identical(compact$added[!is.na(compact$added)], ct$added[!is.na(ct$added)])

  df = tibble(g=c("Total", "B", "A"), x=c(1, NA, 2), y=c(1, 2, NA))
  ct = crosstable(df, -g, by=g, showNA="no", funs=mean, unique_numeric=0)
  expect_equal(as.numeric(ct[['"Total"']]), c(1, 1))
})

test_that("quoting reserved levels cannot merge existing quoted levels", {
  df = tibble(g=c("Total", '"Total"', "A"), x=1:3)
  expect_error(crosstable(df, x, by=g, unique_numeric=0),
               class="crosstable_reserved_level_error")
  df = tibble(x=factor(c("NA", '"NA"', NA)))
  expect_error(crosstable(df), class="crosstable_reserved_level_error")
})

test_that("reserved correlation column names are quoted", {
  df = tibble(x=1:5, y=c(1, 3, 2, 5, 4))
  ref = crosstable(df, x, by=y, test=TRUE, unique_numeric=0)
  for(nm in c(".id", "label", "variable", "Total", "test", "effect")){
    names(df)[2] = nm
    ct = crosstable(df, x, by=all_of(nm), test=TRUE, unique_numeric=0, label=FALSE)
    expect_identical(names(ct), c(".id", "label", "variable", glue('"{nm}"') %>% as.character(), "test"))
    expect_identical(ct[[glue('"{nm}"')]], ref$y)
    expect_identical(ct$test, ref$test)
  }
  df = tibble(x=1:5, y=c(1, 3, 2, 5, 4)) %>% apply_labels(y="label")
  ct = crosstable(df, x, by=y, unique_numeric=0)
  expect_identical(ct[['"label"']], ref$y)
})

test_that("categorical row labels do not collide with missing and total rows", {
  df = tibble(g=factor(rep(c("NA", "Total", NA), each=3), levels=c("Total", "NA")),
              cat=factor(rep(c("Total", "NA", NA), 3), levels=c("NA", "Total")))
  ct = crosstable(df, cat, by=g, total=TRUE, percent_pattern="{n}")
  expect_identical(ct$variable, c('"NA"', '"Total"', "NA", "Total"))
  expect_equal(as.numeric(ct[['"NA"']][1:3]), c(1, 1, 1))
  expect_equal(as.numeric(ct[["NA"]][1:3]), c(1, 1, 1))

  single = crosstable(df, cat, showNA="no")
  expect_identical(single$variable, c('"NA"', "Total"))
})

test_that("multi-by distinguishes literal NA from missing components", {
  df = tibble(g=rep(c("A", "NA", NA), each=3), h="B", num=1:9)
  ct = crosstable(df, num, by=c(g, h), funs=mean)
  expect_equal(as.numeric(ct[['g="NA" & h=B']]), 5)
  expect_equal(as.numeric(ct[["g=NA & h=B"]]), 8)
  expect_equal(as.integer(attr(ct, "by_table")[c('g="NA" & h=B', "g=NA & h=B")]), c(3, 3))

  ct = crosstable(df, num, by=c(g, h), funs=mean, showNA="no")
  expect_equal(as.numeric(ct[["g=NA & h=B"]]), 5)
  expect_false('g="NA" & h=B' %in% names(ct))
})
