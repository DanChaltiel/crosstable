

#' Generic function to compact a table (publication formatting)
#' @description NULL
#' @rdname ct_compact
#' @usage NULL
#'
#' @author Dan Chaltiel
#' @export
ct_compact = function(data, ...){
  UseMethod("ct_compact")
}



#' @name ct_compact
#' @description NULL
#' @param data the object to compact
#' @param name_from name of the column to be collapsed when compacting
#' @param name_to name of the column that will receive the collapsed column. Will be created if it doesn't exist.
#' @param ... additional arguments (not used)
#' @param id_from name of the columns to use as cut-off. Useful when successive `name_from` have the same value.
#' @param collapse Levels to collapse into one row. Groups with one or two rows and exactly one matching level are eligible, unless they contain a missing-value row. Multiple matching levels within a group raise an error. For crosstables, collapsing is not allowed when `total` is `"column"` or `"both"`.
#' @param na_values Values in `name_to` that are treated as missing and prevent collapsing a group. Defaults to `NA` for data.frames; crosstables use `NA` and `"NA"`.
#' @param keep_id whether to keep `id_from` in the output.
#' @param wrap_cols name of the columns to wrap
#' @param rtn_flextable whether to return a formatted [flextable::flextable()] object or a simple `data.frame`
#' @rdname ct_compact
#'
#' @author Dan Chaltiel
#' @export
#' @importFrom checkmate assert_scalar
#' @importFrom cli cli_abort
#' @importFrom dplyr across all_of any_of arrange bind_rows distinct everything filter if_else lag mutate n pull row_number select summarise
#' @importFrom flextable align bold border
#' @importFrom officer fp_border
#' @importFrom stats na.omit
#' @importFrom tidyr replace_na
#'
#' @return a compacted data.frame
#'
#' @examples
#' #dataframes
#' x=iris[c(1:5,51:55,101:105),]
#' ct_compact(x, name_from="Species")
#' ct_compact(x, name_from="Species", name_to="Petal.Length")
#' x$Species2 = substr(x$Species, 1, 1)
#' ct_compact(x, name_from="Species", wrap_cols="Species2")
#' ct_compact(x, name_from="Species", id_from="Species2") #cut on "v"
ct_compact.data.frame = function(data, name_from, name_to="variable", ...,
                                 id_from=name_from, keep_id=TRUE,
                                 collapse=NULL,
                                 wrap_cols=NULL, rtn_flextable=FALSE, na_values=NA){
  assert_scalar(name_from)
  assert_scalar(name_to)
  assert_scalar(id_from)
  id = (data[[id_from]]!=lag(data[[id_from]])) %>% replace_na(TRUE)

  if(is.null(data[[name_to]])) data[[name_to]] = ""
  remove_cols = c(name_from, id_from, "gp", "added")
  if(isTRUE(keep_id)){
    remove_cols = setdiff(remove_cols, id_from)
  }

  data[[name_to]] = as.character(data[[name_to]])
  id_levels = unique(data[[id_from]])
  collapse_grp = NULL
  if(!is.null(collapse) && !isFALSE(collapse)){
    groups = data %>%
      summarise(
        n_rows = n(),
        n_matches = sum(.data[[name_to]] %in% .env$collapse),
        has_na = any(.data[[name_to]] %in% .env$na_values),
        .by=all_of(id_from)
      )
    ambiguous = groups %>%
      filter(n_matches>1) %>%
      pull(all_of(id_from))
    if(length(ambiguous)>0){
      cli_abort(c("Multiple levels match `collapse` in group{?s} {.val {ambiguous}}.",
                  i="Select one level per group or split the table."),
                class="crosstable_collapse_ambiguous_error")
    }
    collapse_grp = groups %>%
      filter(n_rows<=2, n_matches==1, !has_na) %>%
      pull(all_of(id_from))
  }

  rtn = data %>%
    # Create and insert header rows
    distinct(across(all_of(id_from)), !!name_to := as.character(.data[[name_from]])) %>%
    bind_rows(data, .id="added") %>%
    arrange(factor(.data[[id_from]], levels=.env$id_levels), added) %>%
    # Preserve wrapped values before removing rows
    mutate(
      across(all_of(wrap_cols),
             ~if_else(row_number()==1 | .data[[id_from]] %in% .env$collapse_grp,
                      na.omit(.x)[1], NA)),
      .by=all_of(id_from)
    ) %>%
    # Keep the original matching row and replace its level with the label
    filter(!(.data[[id_from]] %in% .env$collapse_grp) |
             (added=="2" & .data[[name_to]] %in% .env$collapse)) %>%
    mutate(
      !!name_to := if_else(.data[[id_from]] %in% .env$collapse_grp,
                           as.character(.data[[name_from]]), .data[[name_to]])
    )
  title_rows = which(replace_na(rtn[[id_from]] != lag(rtn[[id_from]]), TRUE))
  rtn = rtn %>% select(any_of(c(id_from, name_to)), everything(), -any_of(remove_cols))
  rownames(rtn) = NULL #resets row numbers

  # if(TRUE){
  #   x = sort(c(seq(nrow(data)), which(id))) #duplicate rows
  #   nf = sym(name_from)
  #   nt = sym(name_to)
  #   rtn2 = data[x,] %>%
  #     mutate(
  #       across(everything(), as.character),
  #       gp = row_number()==1 | !!ifr!=lag(!!ifr),
  #       !!nt:=ifelse(.data$gp, !!nf, !!nt),
  #       across(any_of(wrap_cols), ~ifelse(.data$gp, .x, "")),
  #       across(-any_of(c(name_to, wrap_cols)), ~ifelse(.data$gp, "", .x)),
  #     ) %>%
  #     select(any_of(c(id_from, name_to)), everything(), -any_of(remove_cols))
  # }

  if(rtn_flextable){
    rtn = rtn %>% flextable %>% border(title_rows, border.top = fp_border()) %>%
      bold(title_rows) %>% align(title_rows, align="left")
  }

  attr(rtn, "title_rows") = id
  rtn
}



#' @description NULL
#' @rdname ct_compact
#'
#' @param label_with_id `glue` pattern to keep the column name along with the label. If `TRUE`, default to `"{label} ({.id})"`.
#'
#' @author Dan Chaltiel
#' @export
#' @importFrom dplyr intersect mutate
#' @importFrom glue glue
#'
#' @examples
#'
#' #crosstables
#' x=crosstable(mtcars2, c(disp,hp,am), by=vs, test=TRUE, effect=TRUE)
#' ct_compact(x)
#' ct_compact(x, name_from=".id")
ct_compact.crosstable = function(data, name_from="label", name_to="variable",
                                 id_from=".id", label_with_id=FALSE, keep_id=TRUE, ...,
                                 collapse=NULL){
  if(2 %in% attr(data, "has_total") && !is.null(collapse) && !isFALSE(collapse)){
    cli_abort("Cannot use `collapse` when the crosstable contains total rows.",
              class="crosstable_collapse_total_error")
  }

  by_levels = attr(data, "by_levels")
  by = attr(data, "by")
  wrap_cols = intersect(names(data), c("test", "effect"))
  if(name_from=="label") rcol=".id" else rcol="label"
  if(!isFALSE(label_with_id)) {
    if(isTRUE(label_with_id)) label_with_id = "{label} ({.id})"
    data = data %>% mutate(label = glue(label_with_id))
  }
  # browser()
  rtn = data %>%
    ct_compact.data.frame(name_from=name_from, name_to=name_to, id_from=id_from,
                          wrap_cols=wrap_cols, keep_id=keep_id, rtn_flextable=FALSE,
                          collapse=collapse, na_values=c(NA, "NA"), ...)

  new_attr_names = setdiff(names(attributes(data)), names(attributes(rtn)))
  attributes(rtn) = c(attributes(rtn), attributes(data)[new_attr_names])
  class(rtn) = c("compacted_crosstable", class(data))
  rtn
}



#' @description NULL
#' @rdname ct_compact
#' @usage NULL
#' @export
#' @importFrom cli cli_abort
ct_compact.default = function(data, ...) {
  cli_abort("{.fun ct_compact} is not defined for object of class {.cls {class(data)}}",
            class="ct_compact_notfound_error")
}

