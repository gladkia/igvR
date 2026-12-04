#----------------------------------------------------------------------------------------------------
# issue #30: on Windows, displaying a quantitative track failed in the browser with
# "Error creating track. Could not determine track type for file: .bedgraph"
#
# igvR serves local track data via URLs of the form "http://host:port?<filepath>".
# igv.js extracts the file name from such a URL by looking for the last "/" (and then
# the first "?").  On Windows, tempfile() returns backslash-separated paths, so igv.js
# derived no file name / format / track type.  conv_fpath_to_uri_fpath() converts the
# separators; these tests run without a browser.
#----------------------------------------------------------------------------------------------------

test_that("conv_fpath_to_uri_fpath converts Windows separators, leaves POSIX alone", {
  f <- igvR:::conv_fpath_to_uri_fpath
  expect_equal(f("C:\\Users\\jdoe\\AppData\\Local\\Temp\\RtmpAB12CD\\file1a2b3c4d.bedgraph"),
               "C:/Users/jdoe/AppData/Local/Temp/RtmpAB12CD/file1a2b3c4d.bedgraph")
  expect_equal(f("/tmp/RtmpAB12CD/file1a2b3c4d.bedgraph"),
               "/tmp/RtmpAB12CD/file1a2b3c4d.bedgraph")
  expect_equal(f("C:\\Temp/RtmpAB12CD\\file.bedgraph"),
               "C:/Temp/RtmpAB12CD/file.bedgraph")
})

# rebind a .display*Track function (default: quantitative) in a child of the igvR namespace, with tempfile()
# returning a simulated Windows path and send() capturing the outgoing message.
capture_display_message <- function(simulated_path, track,
                                    f = igvR:::.displayQuantitativeTrack) {
  captured <- new.env(parent = emptyenv())
  stub_env <- new.env(parent = asNamespace("igvR"))
  stub_env$tempfile <- function(pattern = "file", tmpdir = tempdir(), fileext = "") simulated_path
  stub_env$send <- function(obj, msg) captured$msg <- msg
  # no file I/O: the simulated path is only for the URL (a POSIX path is not writable on Windows)
  stub_env$write.table <- function(...) invisible(NULL)
  rebound <- as.function(c(as.list(formals(f)), list(body(f))), envir = stub_env)
  igv <- new("igvR", uri = "http://localhost:15000", port = 15000,
             websocketConnection = new.env(parent = emptyenv()), quiet = TRUE)
  bv_state <- getFromNamespace("BrowserViz.state", "BrowserViz")
  bv_state$quiet <- TRUE
  invisible(rebound(igv, track))
  captured$msg
}

test_that("quantitative track dataURL is usable by igv.js getFilename on Windows paths", {
  tbl <- data.frame(chrom = rep("chr5", 2), start = c(100, 200), end = c(150, 250),
                    score = c(0.5, 1.5), stringsAsFactors = FALSE)
  track <- DataFrameQuantitativeTrack("quantTest", tbl, autoscale = TRUE)

  msg <- capture_display_message(
    "C:\\Users\\jdoe\\AppData\\Local\\Temp\\RtmpAB12CD\\file1a2b3c4d.bedgraph", track)
  expect_equal(msg$cmd, "displayQuantitativeTrackFromUrl")
  expect_equal(msg$payload$dataURL,
               "http://localhost:15000?C:/Users/jdoe/AppData/Local/Temp/RtmpAB12CD/file1a2b3c4d.bedgraph")
  # igv.js getFilename contract: after last "/" the name must carry the extension
  query <- sub("^[^?]*\\?", "", msg$payload$dataURL)
  filename <- substring(query, max(gregexpr("/", query, fixed = TRUE)[[1]]) + 1)
  expect_equal(filename, "file1a2b3c4d.bedgraph")
})

test_that("quantitative track dataURL unchanged for POSIX paths", {
  tbl <- data.frame(chrom = rep("chr5", 2), start = c(100, 200), end = c(150, 250),
                    score = c(0.5, 1.5), stringsAsFactors = FALSE)
  track <- DataFrameQuantitativeTrack("quantTest", tbl, autoscale = TRUE)

  msg <- capture_display_message("/tmp/RtmpAB12CD/file1a2b3c4d.bedgraph", track)
  expect_equal(msg$payload$dataURL,
               "http://localhost:15000?/tmp/RtmpAB12CD/file1a2b3c4d.bedgraph")
})

test_that("annotation track dataURL is usable by igv.js getFilename on Windows paths", {
  tbl <- data.frame(chrom = rep("chr5", 2), start = c(100, 200), end = c(150, 250),
                    name = c("a", "b"), score = c(1, 2), strand = rep("*", 2),
                    stringsAsFactors = FALSE)
  track <- DataFrameAnnotationTrack("annoTest", tbl)

  msg <- capture_display_message(
    "C:\\Users\\jdoe\\AppData\\Local\\Temp\\RtmpAB12CD\\file9z8y7x6w.bed", track,
    f = igvR:::.displayAnnotationTrack)
  expect_equal(msg$cmd, "displayBedTrackFromUrl")
  expect_equal(msg$payload$dataURL,
               "http://localhost:15000?C:/Users/jdoe/AppData/Local/Temp/RtmpAB12CD/file9z8y7x6w.bed")
})
