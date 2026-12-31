test_that("table helpers support explicit and inherited legends", {
  skip_if_not_installed("xml2")
  doc = officer::read_docx()
  ft = flextable::flextable(head(iris))
  attr(ft, "legend") = "Inherited"
  text = "Explicit"
  doc = body_add_flextable2(doc, ft, bookmark="tab1", legend="{text}",
                            legend_args=list(legend_style="centered"), append_line=FALSE)
  doc = body_add_flextable2(doc, ft, legend=NULL, append_line=FALSE)
  doc = body_add_flextable2(doc, ft, append_line=FALSE)
  xml = officer::docx_body_xml(doc)
  ns = xml2::xml_ns(xml)
  nodes = xml2::xml_find_all(xml, "/w:document/w:body/*[self::w:p or self::w:tbl]", ns)
  expect_equal(xml2::xml_name(nodes), c("p", "tbl", "tbl", "p", "tbl"))
  expect_match(xml2::xml_text(nodes[[1]]), "Explicit", fixed=TRUE)
  styles = officer::styles_info(doc, type="paragraph")
  centered = styles$style_id[styles$style_name=="centered"]
  style = xml2::xml_find_first(nodes[[1]], "w:pPr/w:pStyle", ns)
  expect_equal(xml2::xml_attr(style, "w:val", ns), centered)
  expect_match(xml2::xml_text(nodes[[4]]), "Inherited", fixed=TRUE)
  expect_true("tab1" %in% officer::docx_bookmarks(doc))
})

test_that("image legends follow the figure by default", {
  skip_if_not_installed("xml2")
  skip_if_not(capabilities("png"))
  img = tempfile(fileext=".png")
  withr::defer(unlink(img))
  grDevices::png(img)
  graphics::plot.new()
  grDevices::dev.off()
  crosstable_options(gg_width=2, gg_height=3, units="in", .local=TRUE)
  rlang::local_options(crosstable_fig_width=NULL, crosstable_fig_height=NULL)
  text = "Image legend"
  doc = body_add_figure2(officer::read_docx(), img, bookmark="fig1",
                         legend="{text}", legend_args=list(legend_name="Supplement"))
  xml = officer::docx_body_xml(doc)
  ns = xml2::xml_ns(xml)
  pars = xml2::xml_find_all(xml, "/w:document/w:body/w:p", ns)
  expect_length(pars, 2)
  expect_length(xml2::xml_find_all(pars[[1]], ".//w:drawing", ns), 1)
  expect_match(xml2::xml_text(pars[[2]]), "Supplement", fixed=TRUE)
  expect_match(xml2::xml_text(pars[[2]]), "Image legend", fixed=TRUE)
  expect_true("fig1" %in% officer::docx_bookmarks(doc))
  extent = xml2::xml_find_first(pars[[1]], ".//wp:extent", ns)
  expect_equal(as.numeric(xml2::xml_attr(extent, "cx")), 2*914400)
  expect_equal(as.numeric(xml2::xml_attr(extent, "cy")), 3*914400)

  crosstable_options(fig_width=4, fig_height=5, .local=TRUE)
  doc = body_add_figure2(officer::read_docx(), img)
  xml = officer::docx_body_xml(doc)
  extent = xml2::xml_find_first(xml, "//wp:extent")
  expect_equal(as.numeric(xml2::xml_attr(extent, "cx")), 4*914400)
  expect_equal(as.numeric(xml2::xml_attr(extent, "cy")), 5*914400)
  expect_length(xml2::xml_find_all(xml, "/w:document/w:body/w:p"), 1)
})

test_that("ggplots support inherited legends and explicit dimensions", {
  skip_if_not_installed("xml2")
  skip_if_not_installed("ggplot2")
  p = ggplot2::ggplot(iris, ggplot2::aes(Sepal.Length, Petal.Length)) %>%
    structure(legend="Plot legend") +
    ggplot2::geom_point()
  doc = body_add_figure2(officer::read_docx(), p, w=3, h=3, units="in", res=72)
  xml = officer::docx_body_xml(doc)
  ns = xml2::xml_ns(xml)
  pars = xml2::xml_find_all(xml, "/w:document/w:body/w:p", ns)
  expect_length(pars, 2)
  expect_match(xml2::xml_text(pars[[2]]), "Plot legend", fixed=TRUE)
  expect_length(xml2::xml_find_all(pars[[1]], ".//w:drawing", ns), 1)
})

test_that("figure helper rejects non-image file extensions", {
  src = tempfile(fileext=".docx")
  withr::defer(unlink(src))
  doc = officer::read_docx()
  print(doc, target=src)
  expect_error(body_add_figure2(doc, src), "Unsupported image file extension")
})
