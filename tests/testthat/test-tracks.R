# M2 stage 4/7: the Track classes are igvShiny's, re-exported by igvR;
# displayTrack delegates to igvShiny::loadTrack. All browser-free:
# a recording viewer stands in for the RStudio Viewer, a websocket client
# stands in for the page (same harness as test-navigation.R: httpuv is
# pumped with httpuv::service(), the client's later loop with
# later::run_now(); client$onMessage ADDS handlers -- exactly one per
# client).

skip_if_not_installed("igvShiny")
skip_if_not_installed("httpuv")

#----------------------------------------------------------------------------------------------------
# 1. Re-exported constructors build igvShiny objects.

test_that("the Track check is silent next to rtracklayer's Track class", {
  skip_if_not_installed("rtracklayer")
  loadNamespace("rtracklayer")   # defines its own "Track"; is(x, "Track") then messages
  track <- DataFrameAnnotationTrack("bed", data.frame(chrom = "chr1", start = 100,
                                                      end = 200, name = "a"))
  expect_silent(expect_true(igvR:::.isIgvShinyTrack(track)))
  expect_silent(expect_true(igvR:::.isIgvShinyTrack(Track(trackName = "base"))))
  expect_false(igvR:::.isIgvShinyTrack(GenomicRanges::GRanges("chr1:1-10")))
  expect_false(igvR:::.isIgvShinyTrack("Track"))
  # same class name, other package: rtracklayer's Track and an S3 "Track"
  foreign <- methods::new(methods::getClass("Track", where = asNamespace("rtracklayer")))
  expect_silent(expect_false(igvR:::.isIgvShinyTrack(foreign)))
  expect_silent(expect_false(igvR:::.isIgvShinyTrack(structure(list(), class = "Track"))))
  # a conditional extension of igvShiny's Track counts only when its test passes
  trackDef <- methods::getClass("Track", where = asNamespace("igvShiny"))
  env <- new.env()
  methods::setClass("CondTrackTest", slots = c(accept = "logical"), where = env)
  suppressWarnings(methods::setIs("CondTrackTest", trackDef@className, where = env,
      test = function(object) isTRUE(object@accept),
      coerce = function(from) Track(trackName = "c"), replace = function(from, value) from))
  expect_false(igvR:::.isIgvShinyTrack(methods::new("CondTrackTest", accept = FALSE)))
  expect_true(igvR:::.isIgvShinyTrack(methods::new("CondTrackTest", accept = TRUE)))
  methods::removeClass("CondTrackTest", where = env)
  # an object whose class definition is gone is refused, not an error
  methods::setClass("StaleTrackTest", slots = c(n = "numeric"), where = env)
  stale <- methods::new("StaleTrackTest")
  methods::removeClass("StaleTrackTest", where = env)
  expect_false(igvR:::.isIgvShinyTrack(stale))
})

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
  old <- options(viewer = viewer)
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
  # no shim request/reply frame went out (fire-and-forget load)
  expect_length(framesOfType(page, "igvR"), 0L)

  # deleteTracksOfSameName = FALSE sends no removal; the public call is silent
  # with rtracklayer loaded (no "Found more than one class "Track"", IGVS-50)
  loadNamespace("rtracklayer")
  expect_silent(displayTrack(obj, track, deleteTracksOfSameName = FALSE))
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

test_that("widget path: a CramTrack on local files is served with Range (IGVS-52)", {
  skip_if_not_installed("websocket")
  w <- startTrackIgvR()
  on.exit(closeTrackIgvR(w))
  obj <- w$obj
  tr <- igvR:::.widgetTransport(obj)
  client <- trackClient(tr)
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  page <- trackPage(client)

  # "#", "%20" and "&" are legal in file names ("?" too, except on Windows)
  # and must survive the served url unchanged
  dir <- tempfile()
  dir.create(dir)
  cram <- file.path(dir, "sample%20#1.cram")
  writeBin(as.raw(0:99), cram)
  crai <- file.path(dir, "sample 1&x.crai")
  writeBin(as.raw(100:149), crai)
  # one local, one url; a missing or directory index: refused before any
  # file is registered or anything goes out
  nObjs <- function() length(ls(tr$dataObjs))
  before <- nObjs()
  expect_error(displayTrack(obj, CramTrack("c", cram, "https://example.org/x.crai")),
               "both as local files or both as urls")
  expect_error(displayTrack(obj, CramTrack("c", cram, file.path(dir, "missing.crai"))),
               "local file '.*missing.crai' not found")
  expect_error(displayTrack(obj, CramTrack("c", cram, dir)), "not found")
  expect_identical(nObjs(), before)

  expect_no_error(displayTrack(obj, CramTrack("localCram", cram, crai)))
  expect_true(trackPumpUntil(function() {
    length(framesOfType(page, "loadCramTrackFromURL")) > 0L
  }))
  msg <- framesOfType(page, "loadCramTrackFromURL")[[1]]$message
  expect_identical(msg$trackName, "localCram")
  expect_match(msg$cram, "/dataobj/", fixed = TRUE)
  expect_match(msg$index, "/dataobj/", fixed = TRUE)

  # igv.js reads cram and crai only by range: 206 with the asked bytes
  origin <- sub("^(https?://[^/]+).*$", "\\1", tr$url)
  ranged <- function(u, r = NULL) {
    out <- tempfile()
    hdr <- tempfile()
    system2("curl", c("-s", "--noproxy", "127.0.0.1,localhost", if (!is.null(r)) c("-r", r),
                      "-D", hdr, "-o", out, paste0(origin, u)), wait = FALSE)
    trackPumpUntil(function() {
      file.exists(hdr) && file.exists(out) &&
        any(grepl("^HTTP", readLines(hdr, warn = FALSE)))
    })
    trackPumpUntil(function() FALSE, seconds = 0.3)
    list(status = sub("^HTTP/[0-9.]+ ([0-9]+).*$", "\\1",
                      grep("^HTTP", readLines(hdr, warn = FALSE), value = TRUE)[1]),
         body = readBin(out, "raw", 1000))
  }
  got <- ranged(msg$cram, "10-19")
  expect_identical(got$status, "206")
  expect_identical(got$body, as.raw(10:19))
  got <- ranged(msg$index, "0-4")
  expect_identical(got$status, "206")
  expect_identical(got$body, as.raw(100:104))
  # igv.js 3.8.4 fetches the crai whole, with no Range header
  got <- ranged(msg$index)
  expect_identical(got$status, "200")
  expect_identical(got$body, as.raw(100:149))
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

test_that("widget path: a url VariantTrack is sent as one igv.js config", {
  skip_if_not_installed("websocket")
  w <- startTrackIgvR()
  on.exit(closeTrackIgvR(w))
  obj <- w$obj
  client <- trackClient(igvR:::.widgetTransport(obj))
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  page <- trackPage(client)

  displayTrack(obj, VariantTrack("url vcf",
                                 list(data = "https://example.org/x.vcf.gz",
                                      index = "https://example.org/x.vcf.gz.tbi")))
  displayTrack(obj, VariantTrack("no index",
                                 list(data = "https://example.org/y.vcf", index = "")))
  expect_true(trackPumpUntil(function() length(framesOfType(page, "loadTrackConfig")) == 2L))
  sent <- framesOfType(page, "loadTrackConfig")
  expect_identical(sent[[1]]$message$type, "variant")
  expect_identical(sent[[1]]$message$url, "https://example.org/x.vcf.gz")
  expect_identical(sent[[1]]$message$indexURL, "https://example.org/x.vcf.gz.tbi")
  expect_identical(sent[[2]]$message$url, "https://example.org/y.vcf")
  expect_false("indexURL" %in% names(sent[[2]]$message))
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

  # relative urls mean nothing outside a Shiny app, for the index too
  urlVcf <- VariantTrack("url vcf", list(data = "tracks/x.vcf.gz", index = ""))
  expect_error(displayTrack(obj, urlVcf), "'tracks/x.vcf.gz' is not supported")
  urlVcf <- VariantTrack("url vcf", list(data = "https://example.org/x.vcf.gz",
                                         index = "x.vcf.gz.tbi"))
  expect_error(displayTrack(obj, urlVcf), "'x.vcf.gz.tbi' is not supported")
  urlVcf <- VariantTrack("url vcf", list(data = "https://", index = ""))
  expect_error(displayTrack(obj, urlVcf), "'https://' is not supported")
  expect_error(displayTrack(obj, "not a track"), "Track object")
  # frames arrive in order: once a later track is in, a frame from the refused
  # calls would be in too
  vcfTrack <- VariantTrack("vcf object", VariantAnnotation::readVcf(
    system.file("extdata", "ex2.vcf", package = "VariantAnnotation"), "hg19"))
  vcfTrack@vcf.url <- list(data = "unused.vcf", index = "")   # ignored: it has the object
  displayTrack(obj, vcfTrack)
  expect_true(trackPumpUntil(function() length(framesOfType(page, "loadVcfTrack")) == 1L))
  removed <- framesOfType(page, "removeTracksByName")
  expect_identical(unlist(lapply(removed, function(f) f$message$trackNames)), "vcf object")
  expect_length(framesOfType(page, "loadTrackConfig"), 0L)
})
