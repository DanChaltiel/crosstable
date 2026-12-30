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

test_that("landscape sections preserve paper size and final section properties", {
  doc = officer::read_docx()
  doc = body_add_normal(doc, "Before")
  xml = officer::docx_body_xml(doc)
  ns = xml2::xml_ns(xml)
  default = xml2::xml_find_first(xml, "/w:document/w:body/w:sectPr", ns)
  original = as.character(default)
  size = xml2::xml_find_first(default, "w:pgSz", ns)
  dims = as.numeric(c(xml2::xml_attr(size, "w:w", ns), xml2::xml_attr(size, "w:h", ns)))
  ft = flextable::flextable(head(iris))

  doc = body_add_flextable2(doc, ft, legend="Wide table", landscape=TRUE,
                            narrow=c(1, 2), append_line=FALSE)
  doc = body_add_normal(doc, "After")
  sections = xml2::xml_find_all(xml, "/w:document/w:body/w:p/w:pPr/w:sectPr", ns)
  expect_length(sections, 2)
  wide = sections[[2]]
  size = xml2::xml_find_first(wide, "w:pgSz", ns)
  expect_equal(xml2::xml_attr(size, "w:orient", ns), "landscape")
  expect_equal(as.numeric(xml2::xml_attr(size, "w:w", ns)), max(dims))
  expect_equal(as.numeric(xml2::xml_attr(size, "w:h", ns)), min(dims))
  margins = xml2::xml_find_first(wide, "w:pgMar", ns)
  expect_equal(as.numeric(xml2::xml_attr(margins, "w:left", ns)), round(1440/2.54))
  expect_equal(as.numeric(xml2::xml_attr(margins, "w:top", ns)), round(2880/2.54))
  expect_identical(as.character(default), original)
})

test_that("default layout does not introduce section breaks", {
  doc = body_add_flextable2(officer::read_docx(), flextable::flextable(head(iris)))
  xml = officer::docx_body_xml(doc)
  expect_length(xml2::xml_find_all(xml, "//w:pPr/w:sectPr"), 0)
})
