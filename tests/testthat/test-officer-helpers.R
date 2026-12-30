test_that("figure and table helpers support explicit and inherited legends", {
  skip_if_not_installed("xml2")
  doc = officer::read_docx()
  ft = flextable::flextable(head(iris))
  attr(ft, "legend") = "Inherited"
  text = "Explicit"
  doc = body_add_flextable2(doc, ft, legend="{text}", bookmark="tab1",
                            append_line=FALSE)
  doc = body_add_flextable2(doc, ft, legend=NULL, append_line=FALSE)
  doc = body_add_flextable2(doc, ft, legend_position="after", append_line=FALSE)
  xml = officer::docx_body_xml(doc)
  ns = xml2::xml_ns(xml)
  nodes = xml2::xml_find_all(xml, "/w:document/w:body/*[self::w:p or self::w:tbl]", ns)
  expect_equal(xml2::xml_name(nodes), c("p", "tbl", "tbl", "tbl", "p"))
  expect_match(xml2::xml_text(nodes[[1]]), "Explicit", fixed=TRUE)
  expect_match(xml2::xml_text(nodes[[5]]), "Inherited", fixed=TRUE)
  expect_true("tab1" %in% officer::docx_bookmarks(doc))
})

test_that("image legends follow the figure by default", {
  skip_if_not_installed("xml2")
  img = tempfile(fileext=".png")
  on.exit(unlink(img))
  grDevices::png(img)
  graphics::plot.new()
  grDevices::dev.off()
  doc = body_add_figure(officer::read_docx(), img, w=2, h=2,
                        legend="Image legend", bookmark="fig1")
  xml = officer::docx_body_xml(doc)
  ns = xml2::xml_ns(xml)
  pars = xml2::xml_find_all(xml, "/w:document/w:body/w:p", ns)
  expect_length(pars, 2)
  expect_length(xml2::xml_find_all(pars[[1]], ".//w:drawing", ns), 1)
  expect_match(xml2::xml_text(pars[[2]]), "Image legend", fixed=TRUE)
  expect_true("fig1" %in% officer::docx_bookmarks(doc))
})
