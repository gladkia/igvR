# M2 stage 4: the Track classes are igvShiny's, re-exported by igvR;
# displayTrack delegates to igvShiny::loadTrack on the widget path and
# keeps the BrowserViz frames on the default path. All browser-free:
# a recording viewer stands in for the RStudio Viewer, a websocket client
# stands in for the page (same harness as test-navigation.R: httpuv is
# pumped with httpuv::service(), the client's later loop with
# later::run_now(); client$onMessage ADDS handlers -- exactly one per
# client).

skip_if_not_installed("igvShiny")
skip_if_not_installed("httpuv")

#----------------------------------------------------------------------------------------------------
# 1. Re-exported constructors build igvShiny objects.

test_that("re-exported constructors build igvShiny Track objects", {
  tbl.bed <- data.frame(chrom = "chr1", start = c(100, 300), end = c(200, 400),
                        name = c("a", "b"), stringsAsFactors = FALSE)
  tbl.bg <- data.frame(chrom = "chr1", start = c(100, 300), end = c(200, 400),
                       value = c(0.5, 2), stringsAsFactors = FALSE)
  gr <- GenomicRanges::GRanges("chr1:101-200", score = 0.5)
  tracks <- list(
      Track(trackName = "base"),
      DataFrameAnnotationTrack("bed", tbl.bed),
      GRangesAnnotationTrack("grbed", GenomicRanges::GRanges("chr1:101-200")),
      QuantitativeTrack("quant", tbl.bg, fileFormat = "bedGraph"),
      DataFrameQuantitativeTrack("bg", tbl.bg, autoscale = TRUE),
      GRangesQuantitativeTrack("grbg", gr),
      RemoteAlignmentTrack("bam", "https://example.org/x.bam"),
      CramTrack("cram", "https://example.org/x.cram", "https://example.org/x.cram.crai"),
      BedpeInteractionsTrack("bedpe", data.frame(chrom1 = "chr1", start1 = 100, end1 = 200,
                                                 chrom2 = "chr1", start2 = 300, end2 = 400)),
      GFF3Track("gff3", url = "https://example.org/x.gff3.gz"))
  for (x in tracks) {
    expect_true(methods::is(x, "Track"))
    expect_identical(attr(class(x), "package"), "igvShiny")
  }
  # the constructors themselves are igvShiny's functions
  for (f in c("Track", "DataFrameAnnotationTrack", "GRangesAnnotationTrack",
              "QuantitativeTrack", "DataFrameQuantitativeTrack",
              "GRangesQuantitativeTrack", "RemoteAlignmentTrack", "CramTrack",
              "BedpeInteractionsTrack", "GFF3Track", "igvAnnotationTrack")) {
    expect_identical(getExportedValue("igvR", f), getExportedValue("igvShiny", f))
  }
  # trackInfo/trackSize: igvShiny's generics, reaching igvShiny's methods
  expect_identical(getExportedValue("igvR", "trackInfo")@package, "igvShiny")
  expect_identical(getExportedValue("igvR", "trackSize")@package, "igvShiny")
  t <- DataFrameAnnotationTrack("bed", tbl.bed)
  expect_identical(trackInfo(t),
                   list(trackType = "annotation", fileFormat = "bed",
                        source = "file", class = "DataFrameAnnotationTrack"))
  expect_identical(trackSize(t), 2L)
})

test_that("UCSC and VCF/GAlignments constructors build igvShiny objects", {
  skip_if_not_installed("rtracklayer")
  skip_if_not_installed("VariantAnnotation")
  bed <- system.file(package = "rtracklayer", "tests", "test.bed")
  skip_if(!nzchar(bed), "rtracklayer test.bed not installed")
  gr <- rtracklayer::import(bed)
  t1 <- UCSCBedAnnotationTrack("ucsc bed", gr)
  expect_true(methods::is(t1, "Track"))
  expect_identical(attr(class(t1), "package"), "igvShiny")
  bg <- system.file(package = "rtracklayer", "tests", "test.bedGraph")
  t2 <- UCSCBedGraphQuantitativeTrack("ucsc bg", rtracklayer::import(bg))
  expect_identical(attr(class(t2), "package"), "igvShiny")
  # R4: trackHeight is honoured now (igvR always used 50)
  t3 <- UCSCBedGraphQuantitativeTrack("ucsc bg", rtracklayer::import(bg), trackHeight = 120)
  expect_identical(t3@height, 120)
  f <- system.file("extdata", "chr22.vcf.gz", package = "VariantAnnotation")
  vcf <- VariantAnnotation::readVcf(f, "hg19")
  t4 <- VariantTrack("vcf", vcf)
  expect_identical(attr(class(t4), "package"), "igvShiny")
  expect_identical(trackSize(t4), length(vcf))
  gal <- GenomicAlignments::GAlignments(
      seqnames = S4Vectors::Rle("chr1"), pos = 100L, cigar = "10M",
      strand = S4Vectors::Rle(BiocGenerics::strand("+")),
      seqinfo = GenomeInfoDb::Seqinfo("chr1", seqlengths = 20000L))
  t5 <- GenomicAlignmentTrack("gal", gal)
  expect_identical(attr(class(t5), "package"), "igvShiny")
  expect_identical(trackSize(t5), 1L)
})

test_that("igvAnnotationTrack dispatches to the fitting igvShiny subclass", {
  tbl <- data.frame(chrom = "chr1", start = 100, end = 200, stringsAsFactors = FALSE)
  expect_s4_class(igvAnnotationTrack("df", tbl), "DataFrameAnnotationTrack")
  gr <- GenomicRanges::GRanges("chr1:101-200")
  expect_s4_class(igvAnnotationTrack("gr", gr), "GRangesAnnotationTrack")
})

#----------------------------------------------------------------------------------------------------
# 2. GWAS rename: GWASTrack() warns as deprecated, returns a GWASTableTrack;
# both igvR GWAS classes extend igvShiny's Track.

test_that("GWASTrack() is a deprecated alias returning a GWASTableTrack", {
  tbl <- data.frame(chrom = c("1", "2"), pos = c(1000, 2000),
                    pval = c(0.01, 0.5), stringsAsFactors = FALSE)
  expect_warning(track <- GWASTrack("gwas", tbl, chrom.col = 1, pos.col = 2, pval.col = 3),
                 "deprecated")
  expect_s4_class(track, "GWASTableTrack")
  expect_identical(track, GWASTableTrack("gwas", tbl, chrom.col = 1, pos.col = 2, pval.col = 3))
  expect_true(methods::is(track, "Track"))
  # the Track superclass is igvShiny's, not rtracklayer's class of the same name
  ext <- methods::getClass("GWASTableTrack")@contains[["Track"]]
  expect_identical(attr(ext@superClass, "package"), "igvShiny")
  expect_identical(trackSize(track), 2L)
})

test_that("GWASUrlTrack keeps its name and extends igvShiny's Track", {
  track <- GWASUrlTrack("gwas url", "https://example.org/gwas.tsv.gz",
                        chrom.col = 1, pos.col = 2, pval.col = 3)
  expect_s4_class(track, "GWASUrlTrack")
  expect_true(methods::is(track, "Track"))
  ext <- methods::getClass("GWASUrlTrack")@contains[["Track"]]
  expect_identical(attr(ext@superClass, "package"), "igvShiny")
  expect_identical(trackInfo(track)$trackType, "gwas")
  expect_identical(trackSize(track), NA_integer_)
  # igvShiny's own GWASTrack is NOT re-exported: igvR's GWASTrack is the alias
  expect_false(identical(getExportedValue("igvR", "GWASTrack"),
                         getExportedValue("igvShiny", "GWASTrack")))
})

#----------------------------------------------------------------------------------------------------
# 3. Widget path: displayTrack sends igvShiny's message, driven by a
# websocket client (one onMessage handler per client).

trackPumpUntil <- function(cond, seconds = 10) {
  deadline <- Sys.time() + seconds
  while (!isTRUE(cond()) && Sys.time() < deadline) {
    httpuv::service(20)
    later::run_now(0.02)
  }
  isTRUE(cond())
}

trackClient <- function(tr) {
  client <- websocket::WebSocket$new(sub("^http", "ws", tr$url),
      headers = c(Origin = sprintf("http://127.0.0.1:%d", tr$port)))
  opened <- new.env(parent = emptyenv())
  opened$flag <- FALSE
  client$onOpen(function(event) opened$flag <- TRUE)
  ok <- trackPumpUntil(function() opened$flag)
  if (!ok) stop("test websocket client did not open")
  client
}

# recording viewer: captures every URL opened, opens nothing real
startTrackIgvR <- function() {
  seen <- new.env(parent = emptyenv())
  seen$urls <- character(0)
  viewer <- function(url) {
    seen$urls <- c(seen$urls, url)
    invisible(NULL)
  }
  old <- options(igvR.transport = "widget", viewer = viewer)
  obj <- tryCatch(igvR(title = "hermes track test"),
                  error = function(e) {
                    options(old)
                    stop(e)
                  })
  list(obj = obj, restore = function() options(old))
}

closeTrackIgvR <- function(w) {
  try(closeWebSocket(w$obj), silent = TRUE)
  w$restore()
}

# the page side: records every frame (one onMessage handler per client)
trackPage <- function(client) {
  page <- new.env(parent = emptyenv())
  page$frames <- list()
  client$onMessage(function(event) {
    page$frames[[length(page$frames) + 1L]] <- jsonlite::fromJSON(event$data)
  })
  page
}

framesOfType <- function(page, type) {
  Filter(function(f) identical(f$type, type), page$frames)
}

test_that("widget path: annotation track sends loadBedTrackFromFile with a served bed file", {
  skip_if_not_installed("websocket")
  w <- startTrackIgvR()
  on.exit(closeTrackIgvR(w))
  obj <- w$obj
  tr <- igvR:::.widgetTransport(obj)
  client <- trackClient(tr)
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  page <- trackPage(client)

  tbl <- data.frame(chrom = rep("chr1", 2), start = c(100, 300), end = c(200, 400),
                    name = c("a", "b"), stringsAsFactors = FALSE)
  track <- DataFrameAnnotationTrack("hermesBed", tbl, color = "red", displayMode = "SQUISHED")
  expect_identical(withVisible(displayTrack(obj, track)),
                   list(value = "", visible = FALSE))
  ok <- trackPumpUntil(function() length(framesOfType(page, "loadBedTrackFromFile")) == 1L)
  expect_true(ok)
  frame <- framesOfType(page, "loadBedTrackFromFile")[[1]]
  expect_identical(frame$message$elementID, "igvR")
  expect_identical(frame$message$trackName, "hermesBed")
  expect_identical(frame$message$color, "red")
  expect_identical(frame$message$displayMode, "SQUISHED")
  # deleteTracksOfSameName = TRUE: igvShiny's removeTracksByName went first
  removals <- framesOfType(page, "removeTracksByName")
  expect_length(removals, 1L)
  expect_identical(removals[[1]]$message$trackNames, "hermesBed")
  # the bed file was written into THIS object's tracks dir, not the shared root
  fname <- basename(frame$message$bedFilepath)
  expect_true(file.exists(file.path(tr$tracksDir, fname)))
  expect_false(file.exists(file.path(igvShiny::get_tracks_dir(), fname)))
  # no BrowserViz-protocol frame went out, nothing was polled
  expect_length(framesOfType(page, "igvR"), 0L)
  expect_false(browserResponseReady(obj))

  # deleteTracksOfSameName = FALSE sends no removal
  displayTrack(obj, track, deleteTracksOfSameName = FALSE)
  ok <- trackPumpUntil(function() length(framesOfType(page, "loadBedTrackFromFile")) == 2L)
  expect_true(ok)
  expect_length(framesOfType(page, "removeTracksByName"), 1L)
})

# review r4: the blank-GFF3 guard runs before widget dispatch, so nothing
# (not even the same-name removal) reaches the page
test_that("widget path: a GFF3Track with neither table nor url sends nothing", {
  skip_if_not_installed("websocket")
  w <- startTrackIgvR()
  on.exit(closeTrackIgvR(w))
  obj <- w$obj
  tr <- igvR:::.widgetTransport(obj)
  client <- trackClient(tr)
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  page <- trackPage(client)
  expect_error(displayTrack(obj, GFF3Track("genes", url = "")), "table or a url")
  # review r6: a relative user url is refused before the loader runs, so
  # not even the same-name removal goes out (also when a private file of
  # that basename exists)
  writeLines("x", file.path(tr$tracksDir, "genes.gff3"))
  expect_error(displayTrack(obj, GFF3Track("genes", url = "tracks/genes.gff3")),
               "url 'tracks/genes.gff3' is not supported")
  expect_error(displayTrack(obj, RemoteAlignmentTrack("r", "tracks/missing.bam")),
               "url 'tracks/missing.bam' is not supported")
  expect_error(displayTrack(obj, CramTrack("c", "https://example.org/x.cram", "x.crai")),
               "url 'x.crai' is not supported")
  # review r7: http substring is not a scheme
  expect_error(displayTrack(obj, GWASUrlTrack("g", "http-summary.tsv", 1, 2, 3)),
               "url 'http-summary.tsv' is not supported")
  trackPumpUntil(function() length(page$frames) > 0L, seconds = 1)
  expect_length(page$frames, 0L)
  # review r7: an upper-case scheme passes; a table-backed GFF3 ignores its urls
  expect_no_error(displayTrack(obj, RemoteAlignmentTrack("r", "HTTPS://example.org/x.bam")))
  gff <- data.frame(seqid = "chr1", source = "s", type = "gene", start = 100L, end = 200L,
                    score = ".", strand = "+", phase = ".", attributes = "ID=g1")
  expect_no_error(displayTrack(obj, GFF3Track("tbl", tbl = gff, indexURL = "unused.tbi")))
})

test_that("widget path: quantitative track sends loadBedGraphTrack with the table inline", {
  skip_if_not_installed("websocket")
  w <- startTrackIgvR()
  on.exit(closeTrackIgvR(w))
  obj <- w$obj
  tr <- igvR:::.widgetTransport(obj)
  client <- trackClient(tr)
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  page <- trackPage(client)

  tbl <- data.frame(chrom = rep("chr1", 2), start = c(100, 300), end = c(200, 400),
                    value = c(0.5, 2), stringsAsFactors = FALSE)
  track <- DataFrameQuantitativeTrack("hermesBg", tbl, color = "blue", autoscale = TRUE)
  displayTrack(obj, track)
  ok <- trackPumpUntil(function() length(framesOfType(page, "loadBedGraphTrack")) == 1L)
  expect_true(ok)
  frame <- framesOfType(page, "loadBedGraphTrack")[[1]]
  expect_identical(frame$message$elementID, "igvR")
  expect_identical(frame$message$trackName, "hermesBg")
  expect_identical(frame$message$color, "blue")
  expect_true(frame$message$autoscale)
  # the features travel inline as a JSON array of row records (igvShiny's
  # json-class string is sent verbatim), no file is written
  inline <- frame$message$tbl
  expect_identical(NROW(inline), 2L)
  expect_equal(inline$value, c(0.5, 2))
  expect_identical(inline$chr[1], "chr1")
  expect_length(framesOfType(page, "igvR"), 0L)
})

test_that("widget path: variant track sends loadVcfTrack with a served vcf file", {
  skip_if_not_installed("websocket")
  skip_if_not_installed("VariantAnnotation")
  w <- startTrackIgvR()
  on.exit(closeTrackIgvR(w))
  obj <- w$obj
  tr <- igvR:::.widgetTransport(obj)
  client <- trackClient(tr)
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  page <- trackPage(client)

  f <- system.file("extdata", "chr22.vcf.gz", package = "VariantAnnotation")
  vcf <- VariantAnnotation::readVcf(f, "hg19")
  track <- VariantTrack("hermesVcf", vcf)
  # the stock hg38 genome has no chr22 entry in the fake session's registry:
  # the reference check is a no-op here, the load proceeds
  displayTrack(obj, track)
  ok <- trackPumpUntil(function() length(framesOfType(page, "loadVcfTrack")) == 1L)
  expect_true(ok)
  frame <- framesOfType(page, "loadVcfTrack")[[1]]
  expect_identical(frame$message$elementID, "igvR")
  expect_identical(frame$message$trackName, "hermesVcf")
  fname <- basename(frame$message$vcfDataFilepath)
  expect_true(file.exists(file.path(tr$tracksDir, fname)))
  expect_false(file.exists(file.path(igvShiny::get_tracks_dir(), fname)))
  expect_length(framesOfType(page, "igvR"), 0L)
})

test_that("widget path: GWAS tracks send loadGwasTrackFlexibleSource", {
  skip_if_not_installed("websocket")
  w <- startTrackIgvR()
  on.exit(closeTrackIgvR(w))
  obj <- w$obj
  tr <- igvR:::.widgetTransport(obj)
  client <- trackClient(tr)
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  page <- trackPage(client)

  tbl <- data.frame(chrom = c("1", "2"), pos = c(1000, 2000),
                    pval = c(0.01, 0.5), stringsAsFactors = FALSE)
  track <- GWASTableTrack("hermesGwas", tbl, chrom.col = 1, pos.col = 2, pval.col = 3,
                          autoscale = FALSE, min = 0, max = 30)
  displayTrack(obj, track)
  ok <- trackPumpUntil(function() length(framesOfType(page, "loadGwasTrackFlexibleSource")) == 1L)
  expect_true(ok)
  frame <- framesOfType(page, "loadGwasTrackFlexibleSource")[[1]]
  expect_identical(frame$message$elementID, "igvR")
  expect_identical(frame$message$trackName, "hermesGwas")
  expect_identical(frame$message$dataMode, "local.url")
  expect_equal(frame$message$columns, list(chromosome = 1, position = 2, value = 3))
  expect_equal(frame$message$max, 30)
  fname <- basename(frame$message$dataUrl)
  expect_true(file.exists(file.path(tr$tracksDir, fname)))

  urlTrack <- GWASUrlTrack("hermesGwasUrl", "https://example.org/gwas.tsv.gz",
                           chrom.col = 12, pos.col = 13, pval.col = 28)
  displayTrack(obj, urlTrack)
  ok <- trackPumpUntil(function() length(framesOfType(page, "loadGwasTrackFlexibleSource")) == 2L)
  expect_true(ok)
  frame <- framesOfType(page, "loadGwasTrackFlexibleSource")[[2]]
  expect_identical(frame$message$dataMode, "remote.url")
  expect_identical(frame$message$dataUrl, "https://example.org/gwas.tsv.gz")
  expect_length(framesOfType(page, "igvR"), 0L)
})

test_that("widget path: types that cannot work error clearly, nothing is sent", {
  skip_if_not_installed("websocket")
  w <- startTrackIgvR()
  on.exit(closeTrackIgvR(w))
  obj <- w$obj
  tr <- igvR:::.widgetTransport(obj)
  client <- trackClient(tr)
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  page <- trackPage(client)

  urlVcf <- VariantTrack("url vcf", list(data = "https://example.org/x.vcf.gz",
                                         index = "https://example.org/x.vcf.gz.tbi"))
  expect_error(displayTrack(obj, urlVcf), "VariantTrack from a url")
  motifTbl <- data.frame(chrom = "chr1", start = 100, end = 200,
                         name = "MotifDb::Hsapiens-HOCOMOCOv10-MEF2C_HUMAN.H10MO.C",
                         stringsAsFactors = FALSE)
  motifTrack <- DataFrameAnnotationTrack("motifs", motifTbl)
  expect_error(displayTrack(obj, motifTrack), "MotifDb")
  expect_error(displayTrack(obj, "not a track"), "Track object")
  expect_length(page$frames, 0L)
})

#----------------------------------------------------------------------------------------------------
# 4. Default path: the old BrowserViz frames, with the re-exported classes
# (send / browserResponseReady / getBrowserResponse mocked, as in
# test-navigation.R "default path").

test_that("default path: displayTrack sends the old BrowserViz frames for igvShiny classes", {
  obj <- methods::new("igvR")
  sent <- new.env(parent = emptyenv())
  sent$msgs <- list()
  with_mocked_bindings(
      send = function(obj, msg) {
        sent$msgs[[length(sent$msgs) + 1L]] <- msg
        invisible(NULL)
      },
      browserResponseReady = function(obj) TRUE,
      getBrowserResponse = function(obj) "",
      .startTransport = function(...) stop("default path must not start a transport"),
      .package = "igvR",
      code = {
        tbl <- data.frame(chrom = rep("chr1", 2), start = c(100, 300), end = c(200, 400),
                          name = c("a", "b"), stringsAsFactors = FALSE)
        ann <- DataFrameAnnotationTrack("ann", tbl, color = "red", displayMode = "SQUISHED")
        expect_identical(displayTrack(obj, ann), "")
        # removal first, then the display frame (the old protocol)
        expect_identical(sent$msgs[[1]]$cmd, "removeTracksByName")
        expect_identical(sent$msgs[[1]]$payload, "ann")
        expect_identical(sent$msgs[[2]]$cmd, "displayBedTrackFromUrl")
        expect_identical(sent$msgs[[2]]$callback, "handleResponse")
        expect_identical(sent$msgs[[2]]$status, "request")
        expect_identical(sent$msgs[[2]]$payload$name, "ann")
        expect_identical(sent$msgs[[2]]$payload$color, "red")
        expect_identical(sent$msgs[[2]]$payload$displayMode, "SQUISHED")
        expect_true(grepl("^http.*\\?.*\\.bed$", sent$msgs[[2]]$payload$dataURL))

        bg <- data.frame(chrom = rep("chr1", 2), start = c(100, 300), end = c(200, 400),
                         value = c(0.5, 2), stringsAsFactors = FALSE)
        quant <- DataFrameQuantitativeTrack("quant", bg, autoscale = TRUE)
        displayTrack(obj, quant, deleteTracksOfSameName = FALSE)
        expect_identical(sent$msgs[[3]]$cmd, "displayQuantitativeTrackFromUrl")
        expect_identical(sent$msgs[[3]]$payload$name, "quant")
        expect_true(sent$msgs[[3]]$payload$autoscale)

        gwasTbl <- data.frame(chrom = c("1", "2"), pos = c(1000, 2000),
                              pval = c(0.01, 0.5), stringsAsFactors = FALSE)
        gwas <- GWASTableTrack("gwas", gwasTbl, chrom.col = 1, pos.col = 2, pval.col = 3)
        displayTrack(obj, gwas, deleteTracksOfSameName = FALSE)
        expect_identical(sent$msgs[[4]]$cmd, "displayGWASTrackFromUrl")
        expect_identical(sent$msgs[[4]]$payload$chromCol, 1)
        expect_identical(sent$msgs[[4]]$payload$posCol, 2)
        expect_identical(sent$msgs[[4]]$payload$pvalCol, 3)

        gwasUrl <- GWASUrlTrack("gwasUrl", "https://example.org/gwas.tsv.gz",
                                chrom.col = 12, pos.col = 13, pval.col = 28)
        displayTrack(obj, gwasUrl, deleteTracksOfSameName = FALSE)
        expect_identical(sent$msgs[[5]]$cmd, "displayGWASTrackFromUrl")
        expect_identical(sent$msgs[[5]]$payload$dataURL, "https://example.org/gwas.tsv.gz")

        bedpe <- BedpeInteractionsTrack("bedpe",
            data.frame(chrom1 = "chr1", start1 = 100, end1 = 200,
                       chrom2 = "chr1", start2 = 300, end2 = 400))
        displayTrack(obj, bedpe, deleteTracksOfSameName = FALSE)
        expect_identical(sent$msgs[[6]]$cmd, "displayBedpeInteractionsTrackFromUrl")

        cram <- CramTrack("cram", "https://example.org/x.cram", "https://example.org/x.cram.crai")
        displayTrack(obj, cram, deleteTracksOfSameName = FALSE)
        expect_identical(sent$msgs[[7]]$cmd, "displayCramTrackFromUrl")
        expect_identical(sent$msgs[[7]]$payload$dataURL, "https://example.org/x.cram")

        remote <- RemoteAlignmentTrack("remote", "https://example.org/x.bam")
        displayTrack(obj, remote, deleteTracksOfSameName = FALSE)
        expect_identical(sent$msgs[[8]]$cmd, "displayAlignmentTrackFromUrl")
        # R4: bamIndex now defaults to <bamUrl>.bai in the constructor
        expect_identical(sent$msgs[[8]]$payload$indexURL, "https://example.org/x.bam.bai")
      })
  expect_null(igvR:::.widgetTransport(obj))
})

test_that("default path: variant, alignment and GFF3 tracks keep their frames", {
  skip_if_not_installed("VariantAnnotation")
  obj <- methods::new("igvR")
  sent <- new.env(parent = emptyenv())
  sent$msgs <- list()
  with_mocked_bindings(
      send = function(obj, msg) {
        sent$msgs[[length(sent$msgs) + 1L]] <- msg
        invisible(NULL)
      },
      browserResponseReady = function(obj) TRUE,
      getBrowserResponse = function(obj) "",
      .package = "igvR",
      code = {
        f <- system.file("extdata", "chr22.vcf.gz", package = "VariantAnnotation")
        vcf <- VariantAnnotation::readVcf(f, "hg19")
        vt <- VariantTrack("vcf", vcf)
        displayTrack(obj, vt, deleteTracksOfSameName = FALSE)
        expect_identical(sent$msgs[[1]]$cmd, "displayVcfTrackFromUrl")
        expect_identical(sent$msgs[[1]]$payload$name, "vcf")

        gal <- GenomicAlignments::GAlignments(
            seqnames = S4Vectors::Rle("chr1"), pos = 100L, cigar = "10M",
            strand = S4Vectors::Rle(BiocGenerics::strand("+")),
            seqinfo = GenomeInfoDb::Seqinfo("chr1", seqlengths = 20000L))
        at <- GenomicAlignmentTrack("gal", gal)
        displayTrack(obj, at, deleteTracksOfSameName = FALSE)
        expect_identical(sent$msgs[[2]]$cmd, "displayAlignmentTrackFromUrl")

        gff3 <- GFF3Track("gff3", url = "https://example.org/x.gff3.gz",
                          indexURL = "https://example.org/x.gff3.gz.tbi")
        displayTrack(obj, gff3, deleteTracksOfSameName = FALSE)
        expect_identical(sent$msgs[[3]]$cmd, "displayGFF3Track")
        expect_identical(sent$msgs[[3]]$payload$dataURL, "https://example.org/x.gff3.gz")

        # review r1: a url VariantTrack (sourceType "url" since igvShiny's
        # port) still reaches the vcf helper with both urls
        vu <- VariantTrack("vcfUrl", list(data = "https://example.org/x.vcf.gz",
                                          index = "https://example.org/x.vcf.gz.tbi"))
        displayTrack(obj, vu, deleteTracksOfSameName = FALSE)
        expect_identical(sent$msgs[[4]]$cmd, "displayVcfTrackFromUrl")
        expect_identical(sent$msgs[[4]]$payload$dataURL, "https://example.org/x.vcf.gz")
        expect_identical(sent$msgs[[4]]$payload$indexURL, "https://example.org/x.vcf.gz.tbi")

        # review r1: a url GFF3 track without an index sends "" (null hung
        # igvApp.js before its reply)
        g2 <- GFF3Track("gff3noidx", url = "https://example.org/x.gff3")
        displayTrack(obj, g2, deleteTracksOfSameName = FALSE)
        expect_identical(sent$msgs[[5]]$payload$indexURL, "")

        # review r1: an unsupported track errors BEFORE the same-name track
        # is removed
        n <- length(sent$msgs)
        expect_error(displayTrack(obj, Track(trackType = "annotation", sourceType = "url",
                                          fileFormat = "bed", trackName = "bare")),
                     "unrecogized track type")
        expect_length(sent$msgs, n)
        # review r2: metadata of a supported branch, wrong class
        expect_error(displayTrack(obj, Track(trackType = "annotation", sourceType = "file",
                                             fileFormat = "bed", trackName = "sample")),
                     "needs a igvAnnotationTrack")
        # review r2: a blank GFF3 url would hang the browser handler
        expect_error(displayTrack(obj, GFF3Track("blank", url = "")), "table or a")
        expect_length(sent$msgs, n)
      })
})
