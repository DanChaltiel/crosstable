test_that("write_and_open replaces a document only after successful writing", {
  folder = tempfile()
  dir.create(folder)
  on.exit(unlink(folder, recursive=TRUE))
  target = file.path(folder, "report.docx")

  write_and_open(officer::read_docx(), target)
  expect_true(file.exists(target))
  doc = officer::body_add_par(officer::read_docx(), "Replacement")
  write_and_open(doc, target)
  expect_true("Replacement" %in% officer::docx_summary(officer::read_docx(target))$text)
  expect_equal(list.files(folder), "report.docx")

  dated = file.path(folder, "report_2026-01-01.docx")
  write_and_open(doc, target, add_date=as.Date("2026-01-01"))
  expect_true(file.exists(dated))
})

test_that("write_and_open preserves existing bytes if writing fails", {
  folder = tempfile()
  dir.create(folder)
  on.exit(unlink(folder, recursive=TRUE))
  target = file.path(folder, "report.docx")
  original = charToRaw("Original document")
  writeBin(original, target)

  # A custom print method simulates failure after partial writing.
  doc = structure(list(), class="ct_failed_document")
  print.ct_failed_document = function(x, target, ...){
    writeLines("Partial document", target)
    stop("Simulated write failure")
  }
  registerS3method("print", "ct_failed_document", print.ct_failed_document)
  expect_error(write_and_open(doc, target), "Simulated write failure")
  expect_identical(readBin(target, "raw", n=length(original)), original)
  expect_equal(list.files(folder), "report.docx")
})

test_that("write_and_open checks the target before generating the document", {
  folder = tempfile()
  dir.create(folder)
  on.exit(unlink(folder, recursive=TRUE))
  target = file.path(folder, "report.docx")
  dir.create(target)

  expect_error(write_and_open(stop("Document should not be evaluated"), target),
               class="crosstable_permission_denied")
  expect_equal(list.files(folder), "report.docx")
})

test_that("write_and_open cleans up if replacement fails", {
  folder = tempfile()
  dir.create(folder)
  on.exit(unlink(folder, recursive=TRUE))
  target = file.path(folder, "report.docx")

  # The target becomes unavailable after the initial check.
  doc = function(){
    dir.create(target)
    writeLines("Original contents", file.path(target, "keep.txt"))
    officer::read_docx()
  }
  expect_error(write_and_open(doc(), target),
               class="crosstable_document_replace_error")
  expect_equal(readLines(file.path(target, "keep.txt")), "Original contents")
  expect_equal(list.files(folder), "report.docx")
})
