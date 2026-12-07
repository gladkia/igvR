#----------------------------------------------------------------------------------------------------
# issue #30: on Windows, file paths carried backslashes into data URLs and igv.js
# derived no file name / format / track type. conv_fpath_to_uri_fpath() converts the
# separators. The widget transport builds its URLs with file.path() and basename()
# instead; these tests run without a browser.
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
