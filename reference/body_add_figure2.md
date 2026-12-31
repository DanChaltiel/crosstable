# Add a figure to an officer document

Add a figure to an officer document

## Usage

``` r
body_add_figure2(
  doc,
  x,
  width = 6,
  height = 5,
  units = "in",
  style = doc$default_styles$paragraph,
  res = 300,
  ...,
  bookmark = NULL,
  legend = attr(x, "legend"),
  legend_args = list()
)
```

## Arguments

- doc:

  An `rdocx` object from **officer**.

- x:

  A ggplot object or an image filename (PNG, JPEG, GIF, BMP, TIFF, SVG,
  EMF or WMF).

- width, height:

  Width and height of the figure. Can be abbreviated to w and h.
  Defaults can be set via `fig_width` and `fig_height` in
  [`crosstable_options()`](https://danchaltiel.github.io/crosstable/reference/crosstable_options.md).

- units:

  Units for width and height. Defaults to the `units` option in
  [`crosstable_options()`](https://danchaltiel.github.io/crosstable/reference/crosstable_options.md).

- style:

  Paragraph style. Defaults to the `style_image` option in
  [`crosstable_options()`](https://danchaltiel.github.io/crosstable/reference/crosstable_options.md)
  or the document's default paragraph style.

- res:

  Resolution of the PNG image in ppi for ggplots.

- ...:

  Passed to
  [`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html)
  for ggplots or
  [`officer::body_add_img()`](https://davidgohel.github.io/officer/reference/body_add_img.html)
  for image files.

- bookmark:

  Optional. Word bookmark name for the legend.

- legend:

  Legend text. Defaults to the object's `"legend"` attribute; use `NULL`
  to omit the legend. Supports glue and Markdown syntax.

- legend_args:

  Additional named arguments passed to
  [`body_add_figure_legend()`](https://danchaltiel.github.io/crosstable/reference/body_add_legend.md).
  For example, `legend_args=list(legend_style="centered")`.

## Value

The docx object `doc`.

## Details

The legend is added below the figure, via
[`body_add_figure_legend()`](https://danchaltiel.github.io/crosstable/reference/body_add_legend.md).

## See also

[`body_add_flextable2()`](https://danchaltiel.github.io/crosstable/reference/body_add_flextable2.md)

## Examples

``` r
library(officer)
library(ggplot2)
# Set the legend attribute before adding ggplot layers
p = ggplot(iris, aes(Sepal.Length, Petal.Length)) %>%
  structure(legend="Sepal and petal length") +
  geom_point()
doc = read_docx() %>%
  body_add_figure2(p, w=6, h=4, bookmark="iris",
                   legend_args=list(legend_name="Supplementary figure",
                                    par_after=TRUE))
#write_and_open(doc)
```
