# The native XML writer (src/native_xml.cpp) against what CSVToXML.jar wrote for the cases in native_xml/
# (make_cases.R there writes the inputs and tells how the expected files were made), and in place of Java in make_minaj().

test_that("the native writer writes the jar's files and prints its lines on made-up cases", {
  d <- test_path("native_xml")
  cases <- sub("[.]msg$", "", list.files(d, "[.]msg$"))
  expect_gte(length(cases), 20)
  for (b in cases) {
    out <- tempfile(fileext = ".xml")
    r <- minaj:::xml_write_native(file.path(d, paste0(b, ".txt")), file.path(d, "hdr.txt"), out)
    expect_identical(unname(tools::md5sum(out)), unname(tools::md5sum(file.path(d, paste0(b, ".xml")))), label = b)
    expect_identical(r$msgs, readLines(file.path(d, paste0(b, ".msg"))), label = b)
    expect_identical(r$status, if (any(grepl("^Exception", r$msgs))) 1L else 0L, label = b)
    unlink(out)
  }
})

test_that("a missing input file is an error line and an empty file, as with Java", {
  out <- tempfile(fileext = ".xml")
  r <- minaj:::xml_write_native(tempfile(), test_path("native_xml", "hdr.txt"), out)
  expect_identical(r$status, 1L)
  expect_match(r$msgs[2], "^Exception thrown while trying to read csv and header files: java.io.FileNotFoundException")
  expect_identical(file.size(out), 0)
})

test_that("option minaj.xml_writer takes java, native or both, and is native when unset", {
  op <- options(minaj.xml_writer = NULL); on.exit(options(op))
  expect_identical(minaj:::xml_writer(), "native")
  options(minaj.xml_writer = "fast")
  expect_error(minaj:::xml_writer(), "must be \"java\", \"native\" or \"both\"")
})

test_that("without Java, XML files are written natively, and the Java writers stop with the reason", {
  skip_if(nzchar(Sys.which("java")), "Java is installed (this test runs where it is not)")
  op <- options(minaj.xml_writer = NULL, gcamdata.use_java = FALSE); on.exit(options(op))
  open_mini()
  r <- suppressMessages(make_minaj("mini.xml"))
  expect_identical(r$status, "converted")
  expect_true(any(grepl("<coefficient>0.38</coefficient>", readLines(r$file), fixed = TRUE)))
  options(minaj.xml_writer = "both")
  e <- tryCatch(suppressMessages(make_minaj("other.xml"))$status, error = conditionMessage)   # an error or a FAILED status
  expect_match(paste(e, collapse = " "), "java not found .* option minaj.xml_writer is \"both\"")
})

test_that("make_minaj writes the same file with the native writer, and \"both\" logs the comparison", {
  skip_if_no_java(); open_mini()
  op <- options(minaj.xml_writer = "java"); on.exit(options(op))
  j <- suppressMessages(make_minaj("mini.xml"))
  md5 <- unname(tools::md5sum(j$file)); unlink(j$file)
  options(minaj.xml_writer = "native")
  minaj:::forget_code()                                                     # not from the store: convert again
  n <- suppressMessages(make_minaj("other.xml"))
  expect_identical(n$status, "converted")
  options(minaj.xml_writer = "both")
  edit_mini("inst/extdata/mini/A200.coef.csv", function(x) sub(",2.6$", ",2.7", x))
  b <- suppressMessages(make_minaj("mini.xml"))
  expect_identical(b$status, "converted")
  log <- utils::read.csv(file.path(minaj:::.nm$state_dir, "native_xml_check.csv"))
  expect_identical(log$xml, "mini.xml")
  expect_true(log$same_file && log$same_messages)
  expect_false(identical(unname(tools::md5sum(b$file)), md5))             # the edit reached the file
})

test_that("background writers use the native writer, and a tree whose writer differs is written with Java", {
  skip_if_no_java()
  build <- function(writer, edit = NULL) {
    open_mini(); op <- options(minaj.xml_workers = 2L, minaj.xml_writer = writer); on.exit(options(op))
    if (!is.null(edit)) edit_mini("R/xml.R", edit)
    m <- capture_messages(driver_minaj())
    list(msgs = m, md5 = unname(tools::md5sum(file.path(info_minaj()$dest, c("mini.xml", "other.xml")))))
  }
  j <- build("java"); n <- build("native"); b <- build("both")
  for (r in list(n, b)) {
    expect_match(r$msgs, "converted 2, copied 0, unchanged 0, failed 0", all = FALSE)
    expect_match(r$msgs, "waiting for 2 XML files being written", all = FALSE)
    expect_identical(r$md5, j$md5)
  }
  log <- utils::read.csv(file.path(minaj:::.nm$state_dir, "native_xml_check.csv"))
  expect_setequal(log$xml, c("mini.xml", "other.xml"))
  expect_true(all(log$same_file & log$same_messages))
  expect_false(any(log$pid == Sys.getpid()))                                # in background processes, not redone here
  pre <- build("native", function(x) sub("^(\\s*)tmpfn <- tempfile\\(\\)$", "\\1dot$data_tables <- dot$data_tables[1]\n\\1tmpfn <- tempfile()", x))
  expect_match(pre$msgs, "are written with Java: this tree's XML writer differs", all = FALSE)
  expect_match(pre$msgs, "converted 2, copied 0, unchanged 0, failed 0", all = FALSE)
})
