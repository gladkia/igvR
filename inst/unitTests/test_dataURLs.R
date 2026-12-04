# test_dataURLs.R
#----------------------------------------------------------------------------------------------------
# browser-free tests for issue #30: "Error creating track. Could not determine track type
# for file: .bedgraph"
#
# igvR serves local track data with URLs of the form "http://host:port?<filepath>".
# igv.js (inst/browserCode/lib/igv-2.13.9.js, getFilename$1 at line 7462) extracts the
# file name from such a URL by looking for the last "/" and then the first "?".  On
# Windows, tempfile() returns backslash-separated paths, so the raw path contains no
# "/" and igv.js derives no file name, no format, no track type -- the browser then
# reports "Could not determine track type".
#
# these tests run without a browser: they simulate Windows-style tempfile() paths and
# capture the websocket message that displayTrack() would send.
#----------------------------------------------------------------------------------------------------
library(RUnit)
library(igvR)
#----------------------------------------------------------------------------------------------------
runTests <- function()
{
   test_conv_fpath_to_uri_fpath()
   test_displayQuantitativeTrack.windowsTempPath()
   test_displayQuantitativeTrack.posixTempPath()
   test_displayAnnotationTrack.windowsTempPath()

} # runTests
#----------------------------------------------------------------------------------------------------
test_conv_fpath_to_uri_fpath <- function()
{
   message(sprintf("--- test_conv_fpath_to_uri_fpath"))

   f <- igvR:::conv_fpath_to_uri_fpath

   windows.path <- "C:\\Users\\jdoe\\AppData\\Local\\Temp\\RtmpAB12CD\\file1a2b3c4d.bedgraph"
   checkEquals(f(windows.path),
               "C:/Users/jdoe/AppData/Local/Temp/RtmpAB12CD/file1a2b3c4d.bedgraph")

   # POSIX paths pass through unchanged
   posix.path <- "/tmp/RtmpAB12CD/file1a2b3c4d.bedgraph"
   checkEquals(f(posix.path), posix.path)

   # mixed separators (Windows accepts both)
   checkEquals(f("C:\\Temp/RtmpAB12CD\\file.bedgraph"),
               "C:/Temp/RtmpAB12CD/file.bedgraph")

} # test_conv_fpath_to_uri_fpath
#----------------------------------------------------------------------------------------------------
# helper: rebind a .display*Track function in a child environment of the igvR namespace
# where tempfile() returns the supplied (simulated) path and send() captures the message.
# no websocket, no server, no browser involved.
captureDisplayMessage <- function(displayFunction, simulatedTempPath, igv, track)
{
   captured <- new.env(parent = emptyenv())
   stub.env <- new.env(parent = asNamespace("igvR"))
   stub.env$tempfile <- function(pattern = "file", tmpdir = tempdir(), fileext = "")
      simulatedTempPath
   stub.env$send <- function(obj, msg) captured$msg <- msg
   rebound <- as.function(c(as.list(formals(displayFunction)), list(body(displayFunction))),
                          envir = stub.env)
   old.wd <- setwd(tempdir())   # so the simulated relative-to-absolute write lands in tempdir()
   on.exit(setwd(old.wd))
   # on POSIX hosts the simulated absolute path may not exist; create its directory
   dir.create(dirname(simulatedTempPath), recursive = TRUE, showWarnings = FALSE)
   invisible(rebound(igv, track))
   captured$msg

} # captureDisplayMessage
#----------------------------------------------------------------------------------------------------
test_displayQuantitativeTrack.windowsTempPath <- function()
{
   message(sprintf("--- test_displayQuantitativeTrack.windowsTempPath"))

   bv.state <- getFromNamespace("BrowserViz.state", "BrowserViz")   # silence BrowserViz:::log
   bv.state$quiet <- TRUE
   igv <- new("igvR", uri = "http://localhost:15000", port = 15000,
              websocketConnection = new.env(parent = emptyenv()), quiet = TRUE)

   tbl <- data.frame(chrom = rep("chr5", 2), start = c(100, 200), end = c(150, 250),
                     score = c(0.5, 1.5), stringsAsFactors = FALSE)
   track <- DataFrameQuantitativeTrack("quantTest", tbl, autoscale = TRUE)

   windows.path <- "C:\\Users\\jdoe\\AppData\\Local\\Temp\\RtmpAB12CD\\file1a2b3c4d.bedgraph"
   msg <- captureDisplayMessage(igvR:::.displayQuantitativeTrack, windows.path, igv, track)

   checkEquals(msg$cmd, "displayQuantitativeTrackFromUrl")

   dataURL <- msg$payload$dataURL
   checkEquals(dataURL,
               "http://localhost:15000?C:/Users/jdoe/AppData/Local/Temp/RtmpAB12CD/file1a2b3c4d.bedgraph")

   # the igv.js getFilename$1() contract: last "/" then first "?" must yield a name
   # with the .bedgraph extension (igv-2.13.9.js:7462-7478)
   query <- sub("^[^?]*\\?", "", dataURL)
   filename <- substring(query, max(gregexpr("/", query, fixed = TRUE)[[1]]) + 1)
   checkEquals(filename, "file1a2b3c4d.bedgraph")

} # test_displayQuantitativeTrack.windowsTempPath
#----------------------------------------------------------------------------------------------------
test_displayQuantitativeTrack.posixTempPath <- function()
{
   message(sprintf("--- test_displayQuantitativeTrack.posixTempPath"))

   bv.state <- getFromNamespace("BrowserViz.state", "BrowserViz")
   bv.state$quiet <- TRUE
   igv <- new("igvR", uri = "http://localhost:15000", port = 15000,
              websocketConnection = new.env(parent = emptyenv()), quiet = TRUE)

   tbl <- data.frame(chrom = rep("chr5", 2), start = c(100, 200), end = c(150, 250),
                     score = c(0.5, 1.5), stringsAsFactors = FALSE)
   track <- DataFrameQuantitativeTrack("quantTest", tbl, autoscale = TRUE)

   posix.path <- "/tmp/RtmpAB12CD/file1a2b3c4d.bedgraph"
   msg <- captureDisplayMessage(igvR:::.displayQuantitativeTrack, posix.path, igv, track)

   # POSIX behavior is unchanged by the fix
   checkEquals(msg$payload$dataURL,
               "http://localhost:15000?/tmp/RtmpAB12CD/file1a2b3c4d.bedgraph")

} # test_displayQuantitativeTrack.posixTempPath
#----------------------------------------------------------------------------------------------------
test_displayAnnotationTrack.windowsTempPath <- function()
{
   message(sprintf("--- test_displayAnnotationTrack.windowsTempPath"))

   bv.state <- getFromNamespace("BrowserViz.state", "BrowserViz")
   bv.state$quiet <- TRUE
   igv <- new("igvR", uri = "http://localhost:15000", port = 15000,
              websocketConnection = new.env(parent = emptyenv()), quiet = TRUE)

   tbl <- data.frame(chrom = rep("chr5", 2), start = c(100, 200), end = c(150, 250),
                     name = c("a", "b"), score = c(1, 2), strand = rep("*", 2),
                     stringsAsFactors = FALSE)
   track <- DataFrameAnnotationTrack("annoTest", tbl)

   windows.path <- "C:\\Users\\jdoe\\AppData\\Local\\Temp\\RtmpAB12CD\\file9z8y7x6w.bed"
   msg <- captureDisplayMessage(igvR:::.displayAnnotationTrack, windows.path, igv, track)

   checkEquals(msg$cmd, "displayBedTrackFromUrl")
   checkEquals(msg$payload$dataURL,
               "http://localhost:15000?C:/Users/jdoe/AppData/Local/Temp/RtmpAB12CD/file9z8y7x6w.bed")

} # test_displayAnnotationTrack.windowsTempPath
#----------------------------------------------------------------------------------------------------
if(!interactive())
   runTests()
