# Alternative to [`flextable::body_add_flextable()`](https://davidgohel.github.io/flextable/reference/body_add_flextable.html)

Extends `body_add_flextable()` by adding:

- a legend above the table, via
  [`body_add_table_legend()`](https://danchaltiel.github.io/crosstable/reference/body_add_legend.md)

- an optional empty line after the table

## Usage

``` r
body_add_flextable2(
  doc,
  x,
  bookmark = NULL,
  append_line = TRUE,
  ...,
  legend = attr(x, "legend"),
  legend_args = list()
)
```

## Arguments

- doc:

  An `rdocx` object from **officer**.

- x:

  A `flextable` object.

- bookmark:

  Optional. Word bookmark name for the legend.

- append_line:

  Whether to add an empty line after the table.

- ...:

  Passed to
  [`flextable::body_add_flextable()`](https://davidgohel.github.io/flextable/reference/body_add_flextable.html).

- legend:

  Legend text. Defaults to the object's `"legend"` attribute; use `NULL`
  to omit the legend. Supports glue and Markdown syntax.

- legend_args:

  Additional named arguments passed to
  [`body_add_table_legend()`](https://danchaltiel.github.io/crosstable/reference/body_add_legend.md).
  For example, `legend_args=list(legend_style="centered")`.

## Value

The docx object `doc`

## Examples

``` r
library(officer)
library(ggplot2)
ft = flextable::flextable(head(iris)) %>%
  structure(legend="The iris dataset")

doc = read_docx() %>%
 body_add_normal("Text before") %>%
 body_add_flextable2(ft, bookmark="iris",
                     legend_args=list(legend_style="centered")) %>%
 body_add_normal("Text after")
write_and_open(doc)
```
