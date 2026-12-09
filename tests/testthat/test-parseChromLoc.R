# Issue #58: getGenomicRegion must report the contig name exactly as igv.js
# does. The chromLoc parser used to prepend "chr" to every name without that
# substring, inventing contigs on custom, RefSeq and Ensembl genomes.
# Browser-free: the parser is called directly, and the widget path (the
# getGenomicRegion method, its widget request and the reply parser) runs
# against a recording fake transport, as in test-generics.R.

skip_if_not_installed("igvShiny")

# bare igvR object with a fake transport; `reply` is the region string the
# (mocked) page answers with. No server, no browser.
regionFakeIgvR <- function() {
  tr <- list(id = "igvR",
             inputs = new.env(parent = emptyenv()),
             expected = new.env(parent = emptyenv()),
             session = list(sendCustomMessage = function(type, message) invisible(NULL)))
  env <- new.env(parent = emptyenv())
  env$transport <- tr
  methods::new("igvR", widgetTransport = env)
}

# widget-path result for a given page reply, through the real
# .widgetGenomicRegion / .genomicRegionFromChromLocString chain
widgetRegion <- function(obj, reply) {
  testthat::local_mocked_bindings(
      .waitForInput = function(tr, name, ...) list(region = reply),
      .package = "igvR", .env = parent.frame())
  getGenomicRegion(obj)
}

test_that("issue #58: custom RefSeq contig keeps its name (NC_045512.2)", {
  x <- igvR:::.parseChromLocString("NC_045512.2:100-600")
  expect_identical(x$chrom, "NC_045512.2")
  expect_identical(x$start, 100L)
  expect_identical(x$end, 600L)
  expect_identical(x$width, 501)
  expect_identical(x$string, "NC_045512.2:100-600")
  # reply parser and widget path agree with the parser
  obj <- regionFakeIgvR()
  y <- widgetRegion(obj, "NC_045512.2:100-600")
  expect_identical(y, x)
  expect_identical(igvR:::.genomicRegionFromChromLocString("NC_045512.2:100-600"), x)
})

test_that("issue #58: UCSC 'chr1' and Ensembl '1' stay distinct contigs", {
  ucsc <- igvR:::.parseChromLocString("chr1:100-600")
  # >= 10 chars: shorter replies hit the plausibility guard upstream
  ensembl <- igvR:::.parseChromLocString("1:1000-6000")
  expect_identical(ucsc$chrom, "chr1")
  expect_identical(ensembl$chrom, "1")
  # the old prefixing collapsed Ensembl '1' onto UCSC 'chr1'
  expect_false(identical(ucsc$chrom, ensembl$chrom))
  obj <- regionFakeIgvR()
  expect_identical(widgetRegion(obj, "chr1:100-600")$chrom, "chr1")
  expect_identical(widgetRegion(obj, "1:1000-6000")$chrom, "1")
})

test_that("issue #58: Ensembl-style contig keeps its name, commas still stripped", {
  x <- igvR:::.parseChromLocString("5:88,717,241-88,884,466")
  expect_identical(x$chrom, "5")
  expect_identical(x$start, 88717241L)
  expect_identical(x$end, 88884466L)
  expect_identical(x$string, "5:88,717,241-88,884,466")
  obj <- regionFakeIgvR()
  expect_identical(widgetRegion(obj, "5:88,717,241-88,884,466"), x)
})

test_that("issue #58: 'chr' as a substring does not drive name handling", {
  # lowercase substring: passed through by old and new code alike
  x <- igvR:::.parseChromLocString("scaffold_chrUn_1:100-600")
  expect_identical(x$chrom, "scaffold_chrUn_1")
  # uppercase CHR contains 'chr' only case-insensitively: the old
  # case-sensitive substring test prepended another prefix ("chrCHR1")
  y <- igvR:::.parseChromLocString("CHR1:100-600")
  expect_identical(y$chrom, "CHR1")
  obj <- regionFakeIgvR()
  expect_identical(widgetRegion(obj, "scaffold_chrUn_1:100-600")$chrom, "scaffold_chrUn_1")
  expect_identical(widgetRegion(obj, "CHR1:100-600")$chrom, "CHR1")
})
