
#' @importFrom dplyr any_of everything mutate rename select
#' @importFrom rlang check_installed
#' @importFrom tibble as_tibble
#' @keywords internal
#' @noRd
cross_survival=function(data_x, data_y, showNA, total, label, surv_digits, times, followup,
                        margin, test, test_args, effect, effect_args){
  check_installed("survival", reason="for survival data to be described using `crosstable()`.")

  stopifnot(ncol(data_x)==1 && (is.null(data_y) || ncol(data_y)==1))
  stopifnot(is.Surv(data_x[[1]]))

  if(label){
    x_name = get_label(data_x)
    y_name = get_label(data_y)
  } else {
    x_name = names(data_x)
    y_name = names(data_y)
  }

  if(is.null(data_y)){
    rtn=summarize_survival_single(data_x[[1]], times=times, followup=followup,
                                  digits=surv_digits, showNA=showNA)
  } else if(is.character.or.factor(data_y[[1]])){
    rtn=summarize_survival_by(data_x[[1]], data_y[[1]], times=times, followup=followup,
                              digits=surv_digits, total=total, showNA=showNA, test=test,
                              test_args=test_args, effect=effect, effect_args=effect_args)
  } else {
    return(NULL)
  }

  rtn = rtn %>%
    rename("label2"=any_of("label")) %>%
    mutate(.id=names(data_x), label=unname(x_name)) %>%
    select(".id", "label", everything()) %>%
    as_tibble()

  rtn
}



#' @importFrom glue glue
#' @importFrom tibble tibble
#' @keywords internal
#' @noRd
summarize_survival_single = function(surv, times, digits, followup, showNA="ifany") {
  stopifnot(is.Surv(surv), identical(attr(surv, "type"), "right"))
  missing = is.na(surv)
  n_na = sum(missing)
  surv = surv[!missing]
  show_missing = showNA=="always" || (showNA=="ifany" && n_na>0)

  if(nrow(surv)==0){
    times = sort(unique(times), na.last=TRUE)
    followup_label = NULL
    if(followup){
      followup_label = "Median follow up [min ; max]"
    }
    variables = c(as.character(glue("t={as.character(times)}")),
                  followup_label, "Median survival")
    rtn = tibble(variable=variables, value=NA_character_)
    if(show_missing){
      rtn = rbind(rtn, c("NA", as.character(n_na)))
    }
    return(rtn)
  }

  fit = survival::survfit(surv~1)
  if(is.null(times)) times = fit$time
  times = sort(unique(times), na.last=TRUE)

  x = summary(fit, times=times, extend=TRUE)
  x$surv[x$n.risk == 0 & x$surv > 0] = NA_real_
  counts = glue("{surv} ({event}/{risk})", surv=format_fixed(x$surv, digits),
                event=x$n.event, risk=x$n.risk)
  rtn = tibble(variable=as.character(glue("t={times}")),
               value=as.character(counts))

  if(followup){
    fit_fu = survival::survfit(.reverse_surv(surv)~1)
    median_fu = summary(fit_fu)$table["median"]
    suiv = .format_followup(surv, median_fu, digits)
    rtn = rbind(rtn, c("Median follow up [min ; max]", suiv))
  }
  rtn = rbind(rtn, c("Median survival", as.character(x$table["median"])))
  if(show_missing){
    rtn = rbind(rtn, c("NA", as.character(n_na)))
  }
  rtn
}


.reverse_surv = function(surv) {
  surv[, 2] = 1 - surv[, 2]
  surv
}

.format_followup = function(surv, median, digits) {
  times = surv[!is.na(surv), 1]
  bounds = if(length(times)) range(times) else c(NA_real_, NA_real_)
  as.character(glue("{round(median, digits)} [{bounds[1]} ; {bounds[2]}]"))
}


#' @importFrom checkmate assert_class
#' @importFrom dplyr everything left_join mutate select
#' @importFrom tibble tibble
#' @importFrom tidyr replace_na
#' @keywords internal
#' @noRd
summarize_survival_by = function(surv, by, times, followup, total, digits, showNA,
                                 test, test_args, effect, effect_args) {
  assert_class(surv, "Surv")
  if(showNA=="no"){
    keep = !is.na(by)
    surv = surv[keep]
    by = by[keep]
    by2 = by
  } else {
    by2 = replace_na(as.character(by), "NA")
  }

  # All strata use the same time grid, including those with no valid survival.
  if(is.null(times)){
    observed = surv[!is.na(surv)]
    times = numeric()
    if(nrow(observed)>0){
      times = survival::survfit(observed~1)$time
    }
  }
  times = sort(unique(times), na.last=TRUE)
  show_missing = showNA=="always" || (showNA=="ifany" && anyNA(surv))
  showNA_x = if(show_missing) "always" else "no"

  followup_label = missing_label = NULL
  if(followup){
    followup_label = "Median follow up [min ; max]"
  }
  if(show_missing){
    missing_label = "NA"
  }
  variables = c(as.character(glue("t={as.character(times)}")),
                followup_label, "Median survival", missing_label)
  rtn = tibble(variable=variables)
  groups = if(is.factor(by2)) levels(droplevels(by2)) else sort(unique(by2))
  for(group in groups){
    x = summarize_survival_single(surv[by2==group], times, digits, followup,
                                  showNA=showNA_x)
    rtn[[group]] = x$value
  }
  if(showNA=="always" && !anyNA(by)){
    rtn[["NA"]] = "no NA"
  }

  .tests=.effect=NULL
  valid = !is.na(surv) & !is.na(by)
  if(showNA=="no"){
    surv = surv[valid]
    by = by[valid]
  }
  if(length(unique(by[!is.na(surv) & !is.na(by)]))>1){
    if(effect){
      e = effect_args$effect_survival(surv, by, effect_args$conf_level)
      .effect = effect_args$effect_display(e, digits=effect_args$digits)
    }
    if(test){
      .tests = test_args$test_display(test_args$test_survival(surv~by),
                                      digits=test_args$plim, method=test_args$show_method)
    }
  } else {
    if(test) .tests = "No test"
    if(effect) .effect = "No Effect"
  }
  if(1 %in% total){
    rtn$Total = summarize_survival_single(surv, times, digits, followup,
                                          showNA=showNA_x)$value
  }
  rtn %>% mutate(test=.tests, effect=.effect) %>%
    select("variable", everything())
}
