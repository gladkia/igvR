# Internal widget transport (M2 stage 1): start/stop, page, per-object
# track serving, security checks (Host / Origin / token / traversal),
# blocking-wait timeout, and a WebSocket round-trip. No browser needed.
#
# Notes on the test harness:
#  * curl is run with wait = FALSE and the server is pumped with
#    httpuv::service() while it runs: a blocking system2(curl) deadlocks
#    against httpuv in non-interactive R.
#  * --noproxy 127.0.0.1,localhost keeps container HTTP proxies out of
#    the way (a bare "*" would be glob-expanded by system2's shell).

skip_if_not_installed("igvShiny")
skip_if_not_installed("httpuv")
skip_if(!nzchar(Sys.which("curl")), "curl not on PATH")

startTestTransport <- function() {
  go <- igvShiny::parseAndValidateGenomeSpec("hg38", initialLocus = "chr1:1-20000")
  igvR:::.startTransport(go)
}

closeTestTransport <- function(tr) {
  if (!is.null(tr)) try(tr$close(), silent = TRUE)
}

# saves the global seed and the RNG kinds; register the returned function
# with on.exit(add = TRUE) at the START of a test, so the state is taken
# before the test changes it. Transport closes go with after = FALSE: they
# run first, because httpuv's stopServer() writes .Random.seed again
saveRngState <- function() {
  env <- globalenv()
  had <- exists(".Random.seed", envir = env, inherits = FALSE)
  seed <- get0(".Random.seed", envir = env, inherits = FALSE)
  kinds <- if (!had) RNGkind()  # with a seed, its first element holds the kinds
  function() {
    if (had) {
      assign(".Random.seed", seed, envir = env)
    } else {
      suppressWarnings(do.call(RNGkind, as.list(kinds)))
      if (exists(".Random.seed", envir = env, inherits = FALSE))
        rm(".Random.seed", envir = env)
    }
  }
}

pump <- function(seconds = 0.2) {
  deadline <- Sys.time() + seconds
  while (Sys.time() < deadline) httpuv::service(20)
}

# run curl against the transport while servicing httpuv; returns the
# response body (or the -w output when extra args request it)
curlTransport <- function(url, extraArgs = character(), timeout = 10) {
  outf <- tempfile()
  system2("curl", c("-s", "--noproxy", "127.0.0.1,localhost", "--path-as-is",
                    extraArgs, url),
          stdout = outf, wait = FALSE)
  deadline <- Sys.time() + timeout
  while (Sys.time() < deadline) {
    httpuv::service(20)
    if (file.exists(outf) && file.info(outf)$size > 0) break
  }
  pump(0.1)
  if (!file.exists(outf)) return("")
  paste(readLines(outf, warn = FALSE), collapse = "\n")
}

curlStatus <- function(url, extraArgs = character()) {
  curlTransport(url, c(extraArgs, "-o", nullfile(), "-w", "%{http_code}"))
}

# htmlwidgets lib path as written into the generated page: the directory
# name embeds the installed htmlwidgets version, so never hardcode it
libScriptPath <- function(html, pkg = "htmlwidgets") {
  pattern <- sprintf('src="(lib/%s-[^"]+/[^"]+\\.js)"', pkg)
  m <- regmatches(html, regexec(pattern, html))[[1]]
  if (length(m) != 2L)
    stop(sprintf("no %s script tag found in page HTML", pkg))
  m[2]
}

wsUpgradeArgs <- function(origin = NULL) {
  args <- c("-H", shQuote("Connection: Upgrade"),
            "-H", shQuote("Upgrade: websocket"),
            "-H", shQuote("Sec-WebSocket-Version: 13"),
            "-H", shQuote("Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ=="))
  if (!is.null(origin))
    args <- c(args, "-H", shQuote(paste0("Origin: ", origin)))
  args
}

test_that("transport starts and stops; close removes site and tracks dir", {
  tr <- startTestTransport()
  on.exit(closeTestTransport(tr))
  expect_true(grepl("^http://127\\.0\\.0\\.1:[0-9]+/[a-z0-9]+/$", tr$url))
  expect_true(dir.exists(tr$tracksDir))
  expect_true(dir.exists(tr$site))
  expect_identical(curlStatus(tr$url), "200")
  tracksDir <- tr$tracksDir
  site <- tr$site
  tr$close()
  expect_false(dir.exists(tracksDir))
  expect_false(dir.exists(site))
  # server is down: curl cannot connect (empty body / 000 status)
  expect_identical(curlStatus(tr$url), "000")
})

test_that("GET / with token serves the page: shim + widget spec, fully offline", {
  tr <- startTestTransport()
  on.exit(closeTestTransport(tr))
  body <- curlTransport(tr$url)
  expect_true(grepl('src="shim.js"', body, fixed = TRUE))
  # htmlwidgets static spec
  expect_true(grepl("application/json", body, fixed = TRUE))
  expect_true(grepl("data-for=", body, fixed = TRUE))
  # no external script/link URLs: everything comes from this server
  ext <- regmatches(body, gregexpr('(src|href)="https?://[^"]*"', body))[[1]]
  expect_identical(length(ext), 0L)
  # the shim itself is served, and before igvShiny.js
  shim <- curlTransport(paste0(tr$url, "shim.js"))
  expect_true(grepl("addCustomMessageHandler", shim, fixed = TRUE))
  shimPos <- regexpr('src="shim.js"', body, fixed = TRUE)
  igvPos <- regexpr("igvShiny.js", body, fixed = TRUE)
  expect_true(shimPos > 0 && igvPos > 0 && shimPos < igvPos)
  # a lib dependency is served through /lib; the directory name carries
  # the installed htmlwidgets version, read it from the page (finding 8)
  libPath <- libScriptPath(body)
  expect_identical(curlStatus(paste0(tr$url, libPath)), "200")
})

test_that("/tracks serves only this object's files", {
  tr1 <- startTestTransport()
  on.exit(closeTestTransport(tr1))
  tr2 <- startTestTransport()
  on.exit(closeTestTransport(tr2), add = TRUE)

  tbl <- data.frame(chrom = "chr1", start = c(1000, 5000), end = c(2000, 7000),
                    name = c("a", "b"))
  track <- igvShiny::DataFrameAnnotationTrack("testBed", tbl, color = "blue")
  igvShiny::loadTrack(tr1$session, tr1$id, track, validateReference = FALSE)
  files <- list.files(tr1$tracksDir)
  expect_length(files, 1L)
  fname <- files[1]
  # the builder wrote to the shared root; the fake session relocated it
  expect_false(file.exists(file.path(igvShiny::get_tracks_dir(), fname)))
  expect_true(file.exists(file.path(tr1$tracksDir, fname)))

  # own object: 200 with the bed content
  body <- curlTransport(paste0(tr1$url, "tracks/", fname))
  expect_true(grepl("chr1", body, fixed = TRUE))
  # query-token form also works
  base1 <- sprintf("http://127.0.0.1:%d", tr1$port)
  expect_identical(curlStatus(sprintf("%s/tracks/%s?token=%s", base1, fname, tr1$token)),
                   "200")
  # another object's server refuses this token (403) ...
  base2 <- sprintf("http://127.0.0.1:%d", tr2$port)
  expect_identical(curlStatus(sprintf("%s/%s/tracks/%s", base2, tr1$token, fname)),
                   "403")
  expect_identical(curlStatus(sprintf("%s/tracks/%s?token=%s", base2, fname, tr1$token)),
                   "403")
  # ... and cannot serve the file under its own token either (404)
  expect_identical(curlStatus(sprintf("%s/tracks/%s", tr2$url, fname)), "404")
})

#----------------------------------------------------------------------------------------------------
# Render-probe defect (2026-12-05): igvShiny::igvShiny() with no Shiny
# session copies a custom localFiles genome into the shared tracks root
# and rewrites the spec to tracks/<basename>; .startTransport() must
# move those copies into the object's own tracks directory before
# writing the page. Without the fix the rewritten fasta URL 404s and
# igv.js reports "Error accessing resource". No browser needed here.
sarsGenomeOptions <- function() {
  ex <- system.file("extdata", "sarsGenome", package = "igvShiny")
  skip_if(!nzchar(ex), "igvShiny sarsGenome example data not installed")
  pick <- function(pattern) file.path(ex, list.files(ex, pattern = pattern)[1])
  igvShiny::parseAndValidateGenomeSpec(
      genomeName = "sars", initialLocus = "NC_045512.2:1-2000",
      stockGenome = FALSE, dataMode = "localFiles",
      fasta = pick("\\.fa$"), fastaIndex = pick("\\.fai$"),
      genomeAnnotation = pick("\\.gff3$"))
}

test_that("custom localFiles genome is served from the object's own tracks dir", {
  go <- sarsGenomeOptions()
  tr <- igvR:::.startTransport(go)
  on.exit(closeTestTransport(tr))

  # the widget spec on the page carries the rewritten tracks/<basename> URLs
  page <- curlTransport(tr$url)
  fastaName <- basename(go$fasta)
  expect_true(grepl(file.path("tracks", fastaName), page, fixed = TRUE))

  # all three rewritten files live in THIS object's tracks dir, and the
  # copies igvShiny() made stay in the shared root (an igvShiny app in the
  # same session may serve them)
  for (nm in c(fastaName, basename(go$fastaIndex), basename(go$annotation))) {
    expect_true(file.exists(file.path(tr$tracksDir, nm)), info = nm)
    expect_true(file.exists(file.path(igvShiny::get_tracks_dir(), nm)), info = nm)
  }
  # the user's original files are untouched
  expect_true(file.exists(go$fasta))
  expect_true(file.exists(go$fastaIndex))
  expect_true(file.exists(go$annotation))

  # the rewritten fasta URL answers 200 with the real content (this is
  # the request that 404'd before the fix)
  fastaUrl <- paste0(tr$url, "tracks/", fastaName)
  expect_identical(curlStatus(fastaUrl), "200")
  body <- curlTransport(fastaUrl)
  original <- paste(readLines(go$fasta, warn = FALSE), collapse = "\n")
  expect_identical(body, original)
  # index and annotation serve too
  expect_identical(curlStatus(paste0(tr$url, "tracks/", basename(go$fastaIndex))),
                   "200")
  expect_identical(curlStatus(paste0(tr$url, "tracks/", basename(go$annotation))),
                   "200")

  # another object cannot serve these files under its own token ...
  tr2 <- startTestTransport()
  on.exit(closeTestTransport(tr2), add = TRUE)
  expect_identical(curlStatus(paste0(tr2$url, "tracks/", fastaName)), "404")
  # ... nor under this object's token (403)
  base2 <- sprintf("http://127.0.0.1:%d", tr2$port)
  expect_identical(curlStatus(sprintf("%s/%s/tracks/%s", base2, tr$token, fastaName)),
                   "403")
})

test_that("custom genome renders when TRACKS_DIR has another basename", {
  root <- file.path(tempfile("igvR-tracksdir-"), "custom-prefix")
  dir.create(root, recursive = TRUE)
  old <- Sys.getenv("TRACKS_DIR", unset = NA)
  Sys.setenv(TRACKS_DIR = root)
  on.exit(if (is.na(old)) Sys.unsetenv("TRACKS_DIR") else Sys.setenv(TRACKS_DIR = old))
  on.exit(unlink(dirname(root), recursive = TRUE), add = TRUE)
  go <- sarsGenomeOptions()
  tr <- igvR:::.startTransport(go)
  on.exit(closeTestTransport(tr), add = TRUE)
  fastaName <- basename(go$fasta)
  page <- curlTransport(tr$url)
  expect_true(grepl(file.path("tracks", fastaName), page, fixed = TRUE))
  expect_false(grepl(file.path("custom-prefix", fastaName), page, fixed = TRUE))
  expect_identical(curlStatus(paste0(tr$url, "tracks/", fastaName)), "200")
})

test_that("custom genome without an annotation (NA) starts and serves the fasta", {
  ex <- system.file("extdata", "sarsGenome", package = "igvShiny")
  skip_if(!nzchar(ex), "igvShiny sarsGenome example data not installed")
  pick <- function(pattern) file.path(ex, list.files(ex, pattern = pattern)[1])
  go <- igvShiny::parseAndValidateGenomeSpec(
      genomeName = "sars", initialLocus = "NC_045512.2:1-2000",
      stockGenome = FALSE, dataMode = "localFiles",
      fasta = pick("\\.fa$"), fastaIndex = pick("\\.fai$"),
      genomeAnnotation = NA_character_)
  tr <- igvR:::.startTransport(go)
  on.exit(closeTestTransport(tr))
  expect_identical(curlStatus(paste0(tr$url, "tracks/", basename(go$fasta))), "200")
})

test_that("two custom-genome transports do not share genome files", {
  go <- sarsGenomeOptions()
  tr1 <- igvR:::.startTransport(go)
  on.exit(closeTestTransport(tr1))
  tr2 <- igvR:::.startTransport(go)
  on.exit(closeTestTransport(tr2), add = TRUE)
  fastaName <- basename(go$fasta)
  # each transport has its own copy; both serve their own
  expect_true(file.exists(file.path(tr1$tracksDir, fastaName)))
  expect_true(file.exists(file.path(tr2$tracksDir, fastaName)))
  expect_identical(curlStatus(paste0(tr1$url, "tracks/", fastaName)), "200")
  expect_identical(curlStatus(paste0(tr2$url, "tracks/", fastaName)), "200")
  # cross-token access is still forbidden
  base1 <- sprintf("http://127.0.0.1:%d", tr1$port)
  expect_identical(curlStatus(sprintf("%s/%s/tracks/%s", base1, tr2$token, fastaName)),
                   "403")
})

test_that("Host header must be 127.0.0.1:<port> or localhost:<port>", {
  tr <- startTestTransport()
  on.exit(closeTestTransport(tr))
  expect_identical(curlStatus(tr$url, c("-H", shQuote("Host: evil.example"))), "403")
  # wrong port also rejected
  expect_identical(curlStatus(tr$url,
      c("-H", shQuote(sprintf("Host: 127.0.0.1:%d", tr$port + 1L)))), "403")
  # localhost:<port> accepted (connect via 127.0.0.1, Host says localhost)
  expect_identical(curlStatus(tr$url,
      c("-H", shQuote(sprintf("Host: localhost:%d", tr$port)))), "200")
  # static-looking routes go through call too: no bypass
  fname <- "probe.txt"
  writeLines("x", file.path(tr$tracksDir, fname))
  expect_identical(curlStatus(paste0(tr$url, "tracks/", fname),
      c("-H", shQuote("Host: evil.example"))), "403")
  expect_identical(curlStatus(paste0(tr$url, libScriptPath(curlTransport(tr$url))),
      c("-H", shQuote("Host: evil.example"))), "403")
})

test_that("requests without (or with a wrong) token get 403", {
  tr <- startTestTransport()
  on.exit(closeTestTransport(tr))
  base <- sprintf("http://127.0.0.1:%d", tr$port)
  expect_identical(curlStatus(paste0(base, "/")), "403")
  expect_identical(curlStatus(file.path(base, "tracks", "x")), "403")
  expect_identical(curlStatus(file.path(base, "shim.js")), "403")
  expect_identical(curlStatus(file.path(base,
      libScriptPath(curlTransport(tr$url)))), "403")
  wrong <- strrep("0", 40)
  expect_identical(curlStatus(sprintf("%s/%s/", base, wrong)), "403")
  expect_identical(curlStatus(sprintf("%s/?token=%s", base, wrong)), "403")
})

# When onHeaders rejects an upgrade, httpuv's close callback on Windows
# tries to rm() a ws connection it never registered and warns
# "object '<address>' not found". Muffle exactly that warning, nothing else.
muffleHttpuvRejectedWs <- function(expr) {
  withCallingHandlers(expr, warning = function(w) {
    if (grepl("^object '[0-9a-f]+' not found$", conditionMessage(w)))
      invokeRestart("muffleWarning")
  })
}

test_that("WebSocket upgrade requires a valid Origin", {
  tr <- startTestTransport()
  on.exit(closeTestTransport(tr))
  goodOrigin <- sprintf("http://127.0.0.1:%d", tr$port)
  wsStatus <- function(...) muffleHttpuvRejectedWs(curlStatus(...))
  expect_identical(wsStatus(tr$url, wsUpgradeArgs("http://evil.example")), "403")
  # missing Origin header entirely
  expect_identical(wsStatus(tr$url, wsUpgradeArgs()), "403")
  # wrong port in an otherwise local origin
  expect_identical(wsStatus(tr$url,
      wsUpgradeArgs(sprintf("http://127.0.0.1:%d", tr$port + 1L))), "403")
  # correct origin: upgrade succeeds (101). --max-time makes curl exit
  # after the switch so %{http_code} is written.
  expect_identical(curlStatus(tr$url,
      c(wsUpgradeArgs(goodOrigin), "--max-time", "2")), "101")
})

test_that("path traversal is rejected (400/404, never 200)", {
  tr <- startTestTransport()
  on.exit(closeTestTransport(tr))
  # a file that exists OUTSIDE the tracks dir, one level up (the shared
  # tracks root): reachable by "../", must never be served
  outside <- file.path(igvShiny::get_tracks_dir(), "outside-secret.txt")
  writeLines("secret", outside)
  on.exit(unlink(outside), add = TRUE)
  # a file under the site dir, reachable from /lib via "../"
  writeLines("site-secret", file.path(tr$site, "site-secret.txt"))
  cases <- c("tracks/../outside-secret.txt",
             "tracks/%2e%2e/outside-secret.txt",
             "tracks/%2e%2e%2foutside-secret.txt",
             "lib/../site-secret.txt")
  for (p in cases) {
    status <- curlStatus(paste0(tr$url, p))
    expect_true(status %in% c("400", "404"),
                info = sprintf("%s answered %s", p, status))
    body <- curlTransport(paste0(tr$url, p))
    expect_false(grepl("secret", body, fixed = TRUE),
                 info = sprintf("%s leaked file content", p))
  }
  # the brief's four literal cases (targets may not exist; still never 200)
  for (p in c("tracks/../x", "tracks/%2e%2e/x", "tracks/%2e%2e%2fx",
              "lib/../../etc/passwd")) {
    status <- curlStatus(paste0(tr$url, p))
    expect_true(status %in% c("400", "404"),
                info = sprintf("%s answered %s", p, status))
  }
  # double-encoded traversal
  expect_true(curlStatus(paste0(tr$url, "tracks/%252e%252e/outside-secret.txt"))
              %in% c("400", "404"))
})

test_that(".waitForInput errors after its timeout, never hangs", {
  tr <- startTestTransport()
  on.exit(closeTestTransport(tr))
  t0 <- Sys.time()
  expect_error(igvR:::.waitForInput(tr, "neverArrives", timeout = 1),
               "timed out")
  elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  expect_true(elapsed >= 0.9 && elapsed < 5,
              info = sprintf("elapsed %.2fs", elapsed))
  # default comes from getOption("igvR.timeout", 30)
  old <- options(igvR.timeout = 1)
  on.exit(options(old), add = TRUE)
  t0 <- Sys.time()
  expect_error(igvR:::.waitForInput(tr, "neverArrives"), "timed out")
  elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  expect_true(elapsed < 5)
})

test_that("WebSocket round-trip: R custom message out, client frame back as input", {
  skip_if_not_installed("websocket")
  tr <- startTestTransport()
  on.exit(closeTestTransport(tr))

  # queue a custom message BEFORE the socket exists: must be flushed on connect
  tr$session$sendCustomMessage("hermesTest", list(payload = "hello-from-R"))

  wsUrl <- sub("^http", "ws", tr$url)
  # browsers send Origin automatically; the R websocket client needs it set
  client <- websocket::WebSocket$new(wsUrl,
      headers = c(Origin = sprintf("http://127.0.0.1:%d", tr$port)))
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  received <- NULL
  opened <- FALSE
  client$onOpen(function(event) opened <<- TRUE)
  client$onMessage(function(event) received <<- event$data)

  deadline <- Sys.time() + 10
  while (is.null(received) && Sys.time() < deadline) {
    httpuv::service(20)
    later::run_now(0.02)
  }
  expect_true(opened)
  expect_false(is.null(received))
  frame <- jsonlite::fromJSON(received)
  expect_identical(frame$type, "hermesTest")
  expect_identical(frame$message$payload, "hello-from-R")

  # client -> R: a setInputValue-style frame lands in tr$inputs
  client$send(as.character(jsonlite::toJSON(
    list(name = "hermesReply", value = "hello-from-client"), auto_unbox = TRUE)))
  value <- igvR:::.waitForInput(tr, "hermesReply", timeout = 10)
  expect_identical(value, "hello-from-client")
})

test_that("Host and Origin checks are case-insensitive", {
  expect_true(igvR:::.transportHostOk("LocalHost:1234", 1234L))
  expect_true(igvR:::.transportOriginOk("HTTP://LOCALHOST:1234", 1234L))
  expect_false(igvR:::.transportHostOk("localhost:1235", 1234L))
})

test_that("token comes from a CSPRNG, not from R's RNG: set.seed does not fix it", {
  restore <- saveRngState()
  on.exit(restore(), add = TRUE)
  set.seed(1)
  tr1 <- startTestTransport()
  on.exit(closeTestTransport(tr1), add = TRUE, after = FALSE)
  set.seed(1)
  tr2 <- startTestTransport()
  on.exit(closeTestTransport(tr2), add = TRUE, after = FALSE)
  expect_false(identical(tr1$token, tr2$token))
  expect_match(tr1$token, "^[0-9a-f]{40}$")
})

test_that(".log prints when not quiet and stays silent when quiet", {
  st <- igvR:::.igvR.logState
  old <- st$quiet
  on.exit(st$quiet <- old)
  st$quiet <- FALSE
  expect_output(igvR:::.log("value %d", 7L), "value 7")
  st$quiet <- TRUE
  expect_silent(igvR:::.log("value %d", 7L))
})

test_that("igvR(quiet = FALSE) turns on .log output", {
  st <- igvR:::.igvR.logState
  old <- st$quiet
  on.exit(st$quiet <- old)
  local_mocked_bindings(.startTransport = function(...) stop("constructor stub"))
  st$quiet <- TRUE
  expect_error(igvR(quiet = FALSE), "constructor stub")
  expect_false(st$quiet)
  expect_error(igvR(quiet = TRUE), "constructor stub")
  expect_true(st$quiet)
})

#----------------------------------------------------------------------------------------------------
# Review-fix tests (PR #53 findings 1-9). All run without a browser.

# pump httpuv AND the websocket client's later loop until cond() or timeout
pumpUntil <- function(cond, seconds = 10) {
  deadline <- Sys.time() + seconds
  while (!isTRUE(cond()) && Sys.time() < deadline) {
    httpuv::service(20)
    later::run_now(0.02)
  }
  isTRUE(cond())
}

openTestClient <- function(tr) {
  client <- websocket::WebSocket$new(sub("^http", "ws", tr$url),
      headers = c(Origin = sprintf("http://127.0.0.1:%d", tr$port)))
  opened <- new.env(parent = emptyenv())
  opened$flag <- FALSE
  client$onOpen(function(event) opened$flag <- TRUE)
  ok <- pumpUntil(function() opened$flag)
  if (!ok) stop("test websocket client did not open")
  client
}

# finding 1: igv.js must reach both the in-memory BAM and its index through
# this transport. Up to igvShiny 1.11.7 they were written to the shared
# tracks root, the payload named only the BAM and igv.js derived
# <bam URL>.bai, so both files had to move to the private /tracks/ route;
# from 1.11.8 (igvShiny#216) both are named in the payload and served with
# Range from /dataobj/. The test follows the URLs the payload carries.
test_that("an in-memory BAM track and its index are served by the transport", {
  skip_if_not_installed("Rsamtools")
  skip_if_not_installed("rtracklayer")
  tr <- startTestTransport()
  on.exit(closeTestTransport(tr))
  gal <- GenomicAlignments::GAlignments(
      seqnames = S4Vectors::Rle(c("chr1", "chr1")), pos = c(100L, 500L),
      cigar = c("10M", "10M"),
      strand = S4Vectors::Rle(BiocGenerics::strand(c("+", "+"))),
      seqinfo = GenomeInfoDb::Seqinfo("chr1", seqlengths = 20000L))
  igvShiny::loadBamTrackFromLocalData(tr$session, tr$id, "hermesBam", gal,
      validateReference = FALSE)
  frames <- lapply(tr$getOutbox(), jsonlite::fromJSON, simplifyVector = FALSE)
  msgs <- Filter(function(f) is.character(f$message$bam), frames)
  expect_length(msgs, 1L)
  msg <- msgs[[1]]$message
  origin <- sub("^(https?://[^/]+).*$", "\\1", tr$url)
  absolute <- function(u) if (startsWith(u, "/")) paste0(origin, u) else paste0(tr$url, u)
  bamUrl <- absolute(msg$bam)
  indexUrl <- if (is.character(msg$index)) absolute(msg$index) else paste0(bamUrl, ".bai")
  expect_true(curlStatus(bamUrl) %in% c("200", "206"), info = bamUrl)
  expect_true(curlStatus(indexUrl) %in% c("200", "206"), info = indexUrl)
  # /dataobj/ (1.11.8+) must honour Range: igv.js reads BAM and index in
  # byte ranges, and a 200 with the whole file is what #216 fixed
  for (u in c(bamUrl, indexUrl)[grepl("/dataobj/", c(bamUrl, indexUrl), fixed = TRUE)])
    expect_identical(curlTransport(u, c("-r", "0-9", "-o", nullfile(),
                                        "-w", "%{http_code}:%{size_download}")),
                     "206:10", info = u)
  # a file under tracks/ (1.11.7: the BAM and the .bai igv.js derives from
  # it) must sit in this transport's own directory, not in the shared root
  rel <- c(msg$bam, if (is.character(msg$index)) msg$index else paste0(msg$bam, ".bai"))
  local <- Filter(function(u) startsWith(u, "tracks/"), rel)
  for (u in local) {
    f <- basename(u)
    expect_true(file.exists(file.path(tr$tracksDir, f)), info = f)
    expect_false(file.exists(file.path(igvShiny::get_tracks_dir(), f)), info = f)
  }
})

# finding 2: file.rename() can return FALSE (e.g. cross-device); the
# unchanged payload must NOT be sent -- error naming the file instead.
test_that("failed track-file relocation errors and names the file", {
  root <- tempfile("hermes-root-")
  dst <- tempfile("hermes-dst-")
  dir.create(root)
  dir.create(dst)
  on.exit(unlink(c(root, dst), recursive = TRUE))
  writeLines("data", file.path(root, "t.bed"))
  # real cross-device failure: /dev/shm is a different filesystem (Linux only;
  # on macOS/Windows dir.create() would warn, and CI fails on test warnings)
  skip_if_not(dir.exists("/dev/shm"), "no /dev/shm on this OS")
  xdevRoot <- tempfile("hermes-xdev-", tmpdir = "/dev/shm")
  skip_if(!dir.create(xdevRoot), "cannot create dir on /dev/shm")
  on.exit(unlink(xdevRoot, recursive = TRUE), add = TRUE)
  writeLines("data", file.path(xdevRoot, "t.bed"))
  expect_error(
      suppressWarnings(igvR:::.transportRelocateFiles(
          list(url = "tracks/t.bed"), xdevRoot, dst)),
      "t\\.bed")
  expect_true(file.exists(file.path(xdevRoot, "t.bed")))
  expect_false(file.exists(file.path(dst, "t.bed")))
  # generic FALSE (mocked): same contract, no filesystem tricks needed
  expect_error(
      with_mocked_bindings(
          igvR:::.transportRelocateFiles(list(url = "tracks/t.bed"), root, dst),
          file.rename = function(from, to) FALSE,
          .package = "base"),
      "t\\.bed")
  expect_false(file.exists(file.path(dst, "t.bed")))
})

# finding 3: page requests at /<token> or /?token= must redirect to the
# canonical /<token>/ so relative resource URLs carry the token.
test_that("page requests redirect to the canonical /<token>/ URL", {
  tr <- startTestTransport()
  on.exit(closeTestTransport(tr))
  base <- sprintf("http://127.0.0.1:%d", tr$port)
  canonicalPath <- sprintf("/%s/", tr$token)
  for (pageUrl in c(file.path(base, tr$token),
                    sprintf("%s/?token=%s", base, tr$token))) {
    out <- curlTransport(pageUrl, c("-o", nullfile(), "-D", "-",
                                    "-w", "%{http_code}"))
    expect_match(out, "302$")
    expect_true(grepl(paste0("Location: ", canonicalPath), out, fixed = TRUE),
                info = out)
  }
  # canonical URL still serves the page itself
  expect_identical(curlStatus(tr$url), "200")
  # following the redirect from /<token> makes shim.js resolvable: the
  # browser resolves src="shim.js" against the FINAL URL /<token>/
  expect_identical(curlStatus(file.path(base, tr$token), "-L"), "200")
  shim <- curlTransport(file.path(base, tr$token), "-L")
  expect_true(grepl('src="shim.js"', shim, fixed = TRUE))
  expect_identical(curlStatus(paste0(tr$url, "shim.js")), "200")
  # query-token form remains valid for resources (no redirect there)
  expect_identical(curlStatus(sprintf("%s/shim.js?token=%s", base, tr$token)),
                   "200")
})

# finding 4: page B connects before page A's close callback runs; A's
# callback must not clear B, or the next message strands in the outbox.
test_that("a replaced socket's close callback does not clear its successor", {
  skip_if_not_installed("websocket")
  tr <- startTestTransport()
  on.exit(closeTestTransport(tr))
  wsSeen <- new.env(parent = emptyenv())
  wsSeen$a <- NULL
  clientA <- openTestClient(tr)
  on.exit(try(clientA$close(), silent = TRUE), add = TRUE)
  wsSeen$a <- tr$getWs()
  expect_false(is.null(wsSeen$a))
  clientB <- openTestClient(tr)
  on.exit(try(clientB$close(), silent = TRUE), add = TRUE)
  wsSeen$b <- tr$getWs()
  expect_false(identical(wsSeen$a, wsSeen$b))
  received <- new.env(parent = emptyenv())
  received$frames <- character(0)
  clientB$onMessage(function(event) {
    received$frames <- c(received$frames, event$data)
  })
  # now let A's close run: its callback fires AFTER B replaced it
  clientA$close()
  pump(0.5)
  # the current socket must still be B's, not cleared by A's callback
  expect_identical(tr$getWs(), wsSeen$b)
  tr$session$sendCustomMessage("afterReplace", list(payload = "for-B"))
  ok <- pumpUntil(function() length(received$frames) > 0L)
  expect_true(ok, info = "message stranded in outbox after A closed")
  frame <- jsonlite::fromJSON(received$frames[1])
  expect_identical(frame$type, "afterReplace")
  expect_identical(frame$message$payload, "for-B")
  expect_length(tr$getOutbox(), 0L)
})

# finding 5: dropping the handle must not keep the server alive forever.
# httpuv keeps the app callbacks alive while the server runs, so they must
# not reach `self`: an unforced factory argument (`self$port`) is a promise
# whose environment is the .startTransport frame, and it alone kept the
# handle alive. The factories force() every argument; this test fails
# (server still 200, directories left) without that.
test_that("garbage-collecting the handle stops the server and cleans up", {
  tr <- startTestTransport()
  url <- tr$url
  site <- tr$site
  tracksDir <- tr$tracksDir
  expect_identical(curlStatus(url), "200")
  rm(tr)
  invisible(gc())
  pump(0.2)
  later::run_now(0.1)
  invisible(gc())
  expect_false(dir.exists(site))
  expect_false(dir.exists(tracksDir))
  expect_identical(curlStatus(url), "000")
})

# stage 4 review: a file-backed track registers igvShiny's cleanup closure
# with session$onSessionEnded; that closure keeps the session, and conn
# (reachable from the server) keeps the closure. The session's closures
# must therefore not reach `self`, or the handle never gets collected.
test_that("a file-backed loadTrack does not keep a dropped handle alive", {
  tr <- startTestTransport()
  url <- tr$url
  tracksDir <- tr$tracksDir
  track <- igvShiny::DataFrameAnnotationTrack(
      "gcBed", data.frame(chrom = "chr1", start = 100L, end = 200L, name = "a"))
  igvShiny::loadTrack(tr$session, tr$id, track, validateReference = FALSE)
  expect_length(list.files(tracksDir, pattern = "[.]bed$"), 1L)
  rm(tr)
  invisible(gc())
  pump(0.2)
  later::run_now(0.1)
  invisible(gc())
  expect_false(dir.exists(tracksDir))
  expect_identical(curlStatus(url), "000")
})

# stage 4 review: TRACKS_DIR changed after the transport started; igvShiny
# then writes into the new root, and the relocation must look there
test_that("track files are found after TRACKS_DIR changes", {
  tr <- startTestTransport()
  on.exit(closeTestTransport(tr))
  newRoot <- tempfile("hermes-newroot-")
  dir.create(newRoot)
  old <- Sys.getenv("TRACKS_DIR", unset = NA)
  Sys.setenv(TRACKS_DIR = newRoot)
  on.exit({
    if (is.na(old)) Sys.unsetenv("TRACKS_DIR") else Sys.setenv(TRACKS_DIR = old)
    unlink(newRoot, recursive = TRUE)
  }, add = TRUE)
  skip_if(normalizePath(igvShiny::get_tracks_dir()) != normalizePath(newRoot),
          "igvShiny does not read TRACKS_DIR at call time")
  track <- igvShiny::DataFrameAnnotationTrack(
      "movedBed", data.frame(chrom = "chr1", start = 100L, end = 200L, name = "a"))
  igvShiny::loadTrack(tr$session, tr$id, track, validateReference = FALSE)
  bed <- list.files(tr$tracksDir, pattern = "[.]bed$")
  expect_length(bed, 1L)
  expect_identical(curlStatus(paste0(tr$url, "tracks/", bed)), "200")
  # a payload naming a file that exists nowhere errors instead of a 404
  expect_error(tr$session$sendCustomMessage("x", list(url = "tracks/nope.bed")),
               "nope\\.bed")
})

# review r2: only file fields are relocated; a track NAME that starts with
# "tracks/" is data, and messages without files never touch TRACKS_DIR
test_that("relocation leaves non-file fields and file-less messages alone", {
  tr <- startTestTransport()
  on.exit(closeTestTransport(tr))
  expect_no_error(tr$session$sendCustomMessage("removeTracksByName",
      list(trackNames = "tracks/sample", elementID = tr$id)))
  track <- igvShiny::DataFrameAnnotationTrack(
      "tracks/sample", data.frame(chrom = "chr1", start = 100L, end = 200L, name = "a"))
  expect_no_error(igvShiny::loadTrack(tr$session, tr$id, track,
                                      validateReference = FALSE))
  expect_length(list.files(tr$tracksDir, pattern = "[.]bed$"), 1L)
  old <- Sys.getenv("TRACKS_DIR", unset = NA)
  Sys.setenv(TRACKS_DIR = file.path(tempfile("hermes-gone-"), "x", "y"))
  on.exit(if (is.na(old)) Sys.unsetenv("TRACKS_DIR") else Sys.setenv(TRACKS_DIR = old),
          add = TRUE)
  expect_no_error(tr$session$sendCustomMessage("showGenomicRegion",
      list(region = "chr1:1-100", elementID = tr$id)))
})

# review r3-r5: an app-relative url a user passes to a remote loader
# ("tracks/reads.bam" for a file in TRACKS_DIR) is refused with a clear
# error, and the user's files (and symlinks) are left untouched. Moving
# took them from other widgets, copying went stale.
test_that("app-relative user urls are refused and the user's files stay", {
  root <- tempfile("hermes-userroot-")
  dir.create(root)
  old <- Sys.getenv("TRACKS_DIR", unset = NA)
  Sys.setenv(TRACKS_DIR = root)
  on.exit({
    if (is.na(old)) Sys.unsetenv("TRACKS_DIR") else Sys.setenv(TRACKS_DIR = old)
    unlink(root, recursive = TRUE)
  })
  skip_if(normalizePath(igvShiny::get_tracks_dir()) != normalizePath(root),
          "igvShiny does not read TRACKS_DIR at call time")
  writeLines("x", file.path(root, "r3.bam"))
  writeLines("x", file.path(root, "r3.bam.bai"))
  tr <- startTestTransport()
  on.exit(closeTestTransport(tr), add = TRUE)
  expect_error(tr$session$sendCustomMessage("loadBamTrackFromURL",
      list(elementID = tr$id, bam = "tracks/r3.bam", index = "tracks/r3.bam.bai")),
      "app-relative url 'tracks/r3.bam' is not supported")
  expect_error(tr$session$sendCustomMessage("loadGFF3TrackFromURL",
      list(elementID = tr$id, dataURL = "tracks/r3.bam", indexURL = "")),
      "not supported")
  expect_true(all(file.exists(file.path(root, c("r3.bam", "r3.bam.bai")))))

  # a symlink to a REGISTERED builder file is still the user's entry
  reg <- igvShiny:::.trackFile(tr$session, ".bed")
  writeLines("chr1\t1\t2", reg)
  link <- file.path(root, "user-link.bed")
  skip_if_not(isTRUE(file.symlink(reg, link)), "no symlinks here")
  expect_error(tr$session$sendCustomMessage("loadBedTrackFromFile",
      list(elementID = tr$id, bedFilepath = "tracks/user-link.bed")), "not supported")
  expect_true(file.exists(link))   # Sys.readlink() is "" on Windows
  expect_true(file.exists(reg))
})

# review r4: builder-written files are still MOVED out of the shared root
test_that("builder-written track files are moved, not copied", {
  tr <- startTestTransport()
  on.exit(closeTestTransport(tr))
  root <- igvShiny::get_tracks_dir()
  before <- list.files(root, pattern = "[.]bed$")
  track <- igvShiny::DataFrameAnnotationTrack(
      "movedOnly", data.frame(chrom = "chr1", start = 100L, end = 200L, name = "a"))
  igvShiny::loadTrack(tr$session, tr$id, track, validateReference = FALSE)
  expect_length(list.files(tr$tracksDir, pattern = "[.]bed$"), 1L)
  expect_identical(list.files(root, pattern = "[.]bed$"), before)
})

# finding 6: a throwing viewer must not leak a running, handle-less server
test_that("viewer error closes the transport and re-raises", {
  go <- igvShiny::parseAndValidateGenomeSpec("hg38", initialLocus = "chr1:1-20000")
  probe <- new.env(parent = emptyenv())
  probe$url <- NULL
  # capture the would-be URL through the viewer before it throws
  old <- options(viewer = function(url) {
    probe$url <- url
    stop("hermes viewer boom")
  })
  on.exit(options(old))
  siteBefore <- list.files(tempdir(), pattern = "^igvR-transport-")
  expect_error(igvR:::.startTransport(go, open = TRUE), "hermes viewer boom")
  expect_false(is.null(probe$url))
  # server must be down and per-object dirs gone
  expect_identical(curlStatus(probe$url), "000")
  token <- regmatches(probe$url, regexec("/([0-9a-f]{40})/", probe$url))[[1]][2]
  expect_false(dir.exists(file.path(igvShiny::get_tracks_dir(), token)))
  siteAfter <- list.files(tempdir(), pattern = "^igvR-transport-")
  expect_identical(siteAfter, siteBefore)
})

test_that("an interrupted viewer closes the transport and the interrupt propagates", {
  go <- igvShiny::parseAndValidateGenomeSpec("hg38", initialLocus = "chr1:1-20000")
  probe <- new.env(parent = emptyenv())
  old <- options(viewer = function(url) {
    probe$url <- url
    stop(structure(class = c("interrupt", "condition"), list(message = "")))
  })
  on.exit(options(old))
  got <- tryCatch(igvR:::.startTransport(go, open = TRUE),
                  interrupt = function(e) "interrupted")
  expect_identical(got, "interrupted")
  expect_identical(curlStatus(probe$url), "000")
})

# finding 7: timeout must be a finite non-negative numeric scalar
test_that(".waitForInput rejects invalid timeouts before waiting", {
  skip_on_os("windows") # parallel::mcparallel needs fork()
  tr <- startTestTransport()
  on.exit(closeTestTransport(tr))
  # Inf/NA/negative would hang or misbehave with the validation reverted;
  # run each probe in a forked child with a hard wall-clock alarm so this
  # test can never hang, even on the unfixed code.
  probe <- function(b, useOption = FALSE) {
    parallel::mcparallel({
      setTimeLimit(elapsed = 5, transient = TRUE)
      tryCatch({
        if (useOption) {
          options(igvR.timeout = b)
          igvR:::.waitForInput(tr, "neverArrives")
        } else {
          igvR:::.waitForInput(tr, "neverArrives", timeout = b)
        }
        "NO-ERROR"
      }, error = function(e) conditionMessage(e))
    })
    res <- parallel::mccollect(wait = TRUE, timeout = 8)[[1]]
    if (is.null(res)) return("HUNG")
    if (inherits(res, "try-error")) {
      cnd <- attr(res, "condition")
      return(if (is.null(cnd)) "UNKNOWN-ERROR" else conditionMessage(cnd))
    }
    as.character(res)
  }
  bad <- list(Inf, -1, NA_real_, "30", c(1, 2), numeric(0))
  for (b in bad) {
    msg <- probe(b)
    expect_match(msg, "finite, non-negative numeric scalar",
                 info = sprintf("timeout=%s gave: %s", paste(format(b), collapse = ","), msg))
  }
  msg <- probe(Inf, useOption = TRUE)
  expect_match(msg, "finite, non-negative numeric scalar", info = msg)
  # NULL cannot be stored in an option (it removes it); pass directly
  expect_error(igvR:::.waitForInput(tr, "neverArrives", timeout = NULL),
               "finite, non-negative numeric scalar")
  # zero is valid: immediate timeout, not a validation error
  expect_error(igvR:::.waitForInput(tr, "neverArrives", timeout = 0), "timed out")
})

# finding 8: the lib path helper must follow whatever version the
# installed htmlwidgets writes, not a hardcoded directory name
test_that("libScriptPath reads the versioned lib dir from the page HTML", {
  fake <- paste0('<script src="lib/htmlwidgets-9.9.9/htmlwidgets.js"></script>',
                 '<script src="lib/igvShiny-1.11.2/igvShiny.js"></script>')
  expect_identical(libScriptPath(fake), "lib/htmlwidgets-9.9.9/htmlwidgets.js")
  expect_identical(libScriptPath(fake, pkg = "igvShiny"),
                   "lib/igvShiny-1.11.2/igvShiny.js")
  expect_error(libScriptPath("<html>no scripts</html>"), "no htmlwidgets script")
  # and on a real generated page
  tr <- startTestTransport()
  on.exit(closeTestTransport(tr))
  p <- libScriptPath(curlTransport(tr$url))
  expect_match(p, "^lib/htmlwidgets-[0-9.]+/htmlwidgets\\.js$")
  expect_identical(curlStatus(paste0(tr$url, p)), "200")
})

# finding 9: shim.js queues frames per type until the handler registers
test_that("shim.js queues early frames per message type (node, no browser)", {
  skip_if(!nzchar(Sys.which("node")), "node not on PATH")
  harness <- system.file(package = "igvR", "transport", "test-shim-node.js")
  skip_if(!nzchar(harness), "node harness not installed")
  shim <- system.file(package = "igvR", "transport", "shim.js")
  out <- system2("node", c(shQuote(harness), shQuote(shim)),
                 stdout = TRUE, stderr = TRUE)
  status <- attr(out, "status")
  expect_true(is.null(status) || identical(status, 0L),
              info = paste(out, collapse = "\n"))
  expect_true(any(grepl("^SHIM TEST PASS", out)),
              info = paste(out, collapse = "\n"))
})

#----------------------------------------------------------------------------------------------------
# M2 stage 7: the widget transport is the only transport. All
# browser-free: a recording viewer stands in for the RStudio Viewer, a
# websocket client stands in for the page where needed.

# start igvR() without opening anything real
startWidgetIgvR <- function(title = "hermes widget test") {
  seen <- new.env(parent = emptyenv())
  seen$url <- NULL
  old <- options(viewer = function(url) {
                   seen$url <- url
                   invisible(NULL)
                 })
  obj <- tryCatch(igvR(title = title),
                  error = function(e) {
                    options(old)
                    stop(e)
                  })
  list(obj = obj, seen = seen, restore = function() options(old))
}

test_that("asking for the removed BrowserViz transport errors", {
  old <- options(igvR.transport = "browserviz")
  on.exit(options(old))
  expect_error(igvR(), "BrowserViz transport was removed")
})

test_that("any other igvR.transport option value is ignored", {
  w <- startWidgetIgvR()
  on.exit(try(closeWebSocket(w$obj), silent = TRUE))
  on.exit(w$restore(), add = TRUE)
  for (val in list("widget", "shiny", "", c("widget", "widget"), 42)) {
    old <- options(igvR.transport = val)
    expect_no_error(obj <- igvR(title = "ignored option"))
    options(old)
    closeWebSocket(obj)
  }
})

test_that("igvR has no BrowserViz superclass", {
  expect_false(extends("igvR", "BrowserViz"))
})

test_that("show() prints the transport state without the tokenised URL", {
  expect_output(show(methods::new("igvR")), "igvR object \\(igvShiny widget\\), not started")
  w <- startWidgetIgvR()
  on.exit(w$restore(), add = TRUE)
  tr <- w$obj@widgetTransport$transport
  expect_identical(capture.output(show(w$obj)),
                   sprintf("igvR object (igvShiny widget), open on port %d", as.integer(tr$port)))
  closeWebSocket(w$obj)
  expect_identical(capture.output(show(w$obj)), "igvR object (igvShiny widget), closed")
})

test_that("setTrackClickFunction and enableMotifLogoPopups need a live transport", {
  obj <- methods::new("igvR")
  expect_error(
      setTrackClickFunction(obj, list(arguments = "track, popoverData", body = "return 1;")),
      "transport is closed")
  expect_error(enableMotifLogoPopups(obj, TRUE), "transport is closed")
  expect_error(enableMotifLogoPopups(obj, "yes"), "status")
})

test_that("deprecated igvR() arguments: one message naming the supplied ones", {
  local_mocked_bindings(.startTransport = function(...) stop("constructor stub"))
  # none supplied: no message
  expect_silent(try(igvR(), silent = TRUE))
  # one supplied: exactly one message naming it
  msgs <- testthat::capture_messages(try(igvR(portRange = 9000:9010), silent = TRUE))
  expect_length(msgs, 1L)
  expect_match(msgs, "portRange")
  expect_match(msgs, "ignored")
  expect_match(msgs, "removed in the next release")
  # all three supplied: still exactly ONE message, naming all three
  msgs <- testthat::capture_messages(
      try(igvR(portRange = 9000:9010, host = "localhost", browserFile = "x.html"),
          silent = TRUE))
  expect_length(msgs, 1L)
  expect_match(msgs, "portRange, host, browserFile")
  # supplied as NULL still counts, and a supplied value is never evaluated
  msgs <- testthat::capture_messages(try(igvR(browserFile = NULL), silent = TRUE))
  expect_length(msgs, 1L)
  expect_match(msgs, "browserFile")
  expect_error(suppressMessages(igvR(browserFile = stop("must not be evaluated"))),
               "constructor stub")
})

test_that("igvR() starts the transport and hands the URL to the viewer", {
  w <- startWidgetIgvR()
  on.exit(try(closeWebSocket(w$obj), silent = TRUE))
  on.exit(w$restore(), add = TRUE)
  obj <- w$obj
  expect_true(is(obj, "igvR"))
  expect_false(is(obj, "BrowserViz"))
  tr <- igvR:::.widgetTransport(obj)
  expect_false(is.null(tr))
  expect_identical(w$seen$url, tr$url)
  expect_identical(curlStatus(tr$url), "200")
})

test_that("widget path: ping is answered by the shim", {
  skip_if_not_installed("websocket")
  w <- startWidgetIgvR()
  on.exit(try(closeWebSocket(w$obj), silent = TRUE))
  on.exit(w$restore(), add = TRUE)
  obj <- w$obj
  tr <- igvR:::.widgetTransport(obj)
  client <- openTestClient(tr)
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  # the page-side handler lives in shim.js; here a websocket client
  # plays the page: answer the igvR ping frame like the shim does
  client$onMessage(function(event) {
    frame <- jsonlite::fromJSON(event$data)
    if (identical(frame$type, "igvR") && identical(frame$message$cmd, "ping"))
      client$send(as.character(jsonlite::toJSON(
          list(name = paste0("browserResponse.", frame$message$id),
               value = "pong"), auto_unbox = TRUE)))
  })
  expect_identical(ping(obj), "pong")
})

test_that("widget path: setBrowserWindowTitle sends setWindowTitle to the page", {
  skip_if_not_installed("websocket")
  w <- startWidgetIgvR()
  on.exit(try(closeWebSocket(w$obj), silent = TRUE))
  on.exit(w$restore(), add = TRUE)
  obj <- w$obj
  tr <- igvR:::.widgetTransport(obj)
  client <- openTestClient(tr)
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  got <- new.env(parent = emptyenv())
  got$title <- NULL
  client$onMessage(function(event) {
    frame <- jsonlite::fromJSON(event$data)
    if (identical(frame$type, "igvR") &&
        identical(frame$message$cmd, "setWindowTitle")) {
      got$title <- frame$message$payload$title
      client$send(as.character(jsonlite::toJSON(
          list(name = paste0("browserResponse.", frame$message$id), value = ""),
          auto_unbox = TRUE)))
    }
  })
  setBrowserWindowTitle(obj, "hermes new title")
  expect_identical(got$title, "hermes new title")
  # kept for the page setGenome() re-renders
  expect_identical(obj@widgetTransport$title, "hermes new title")
})

test_that("widget path: closeWebSocket stops the server and removes the dirs", {
  w <- startWidgetIgvR()
  on.exit(w$restore())
  obj <- w$obj
  tr <- igvR:::.widgetTransport(obj)
  url <- tr$url
  site <- tr$site
  tracksDir <- tr$tracksDir
  expect_identical(curlStatus(url), "200")
  closeWebSocket(obj)
  expect_true(isTRUE(tr$closed))
  expect_null(igvR:::.widgetTransportOpen(obj))
  expect_false(dir.exists(site))
  expect_false(dir.exists(tracksDir))
  expect_identical(curlStatus(url), "000")
  # idempotent: a second close is a no-op, not an error
  expect_no_error(closeWebSocket(obj))
  # further widget requests fail cleanly
  expect_error(ping(obj), "closed")
})

test_that("widget path: a lost reply times out instead of hanging", {
  skip_if_not_installed("websocket")
  w <- startWidgetIgvR()
  on.exit(try(closeWebSocket(w$obj), silent = TRUE))
  on.exit(w$restore(), add = TRUE)
  obj <- w$obj
  tr <- igvR:::.widgetTransport(obj)
  client <- openTestClient(tr)  # connects but never answers
  on.exit(try(client$close(), silent = TRUE), add = TRUE)
  old <- options(igvR.timeout = 1)
  on.exit(options(old), add = TRUE)
  t0 <- Sys.time()
  expect_error(ping(obj), "timed out")
  elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  expect_true(elapsed >= 0.9 && elapsed < 5,
              info = sprintf("elapsed %.2fs", elapsed))
})

#----------------------------------------------------------------------------------------------------
# Issue 74: the random port is drawn from R's RNG; starting a transport must
# leave a script's set.seed() stream untouched

test_that(".startTransport leaves the user's RNG stream as it found it", {
  restore <- saveRngState()
  on.exit(restore(), add = TRUE)
  set.seed(1)
  expected <- runif(3)
  set.seed(1)
  tr <- startTestTransport()
  on.exit(closeTestTransport(tr), add = TRUE, after = FALSE)
  expect_identical(runif(3), expected)
})

test_that("a start keeps the user's cached Box-Muller normal, on return and on a late error", {
  restore <- saveRngState()
  on.exit(restore(), add = TRUE)
  set.seed(1, normal.kind = "Box-Muller")
  expected <- rnorm(2)

  set.seed(1, normal.kind = "Box-Muller")
  first <- rnorm(1)
  tr <- startTestTransport()
  closeTestTransport(tr)
  expect_identical(c(first, rnorm(1)), expected)

  # fail after the port is chosen, at the server bind
  set.seed(1, normal.kind = "Box-Muller")
  first <- rnorm(1)
  local_mocked_bindings(.transportApp = function(...) stop("bind sentinel"))
  expect_error(startTestTransport(), "bind sentinel")
  expect_identical(c(first, rnorm(1)), expected)
})

test_that(".startTransport keeps the RNG kinds when there was no seed", {
  # contract (#74): only a set.seed() stream is left untouched. Without a
  # seed, httpuv's Rcpp calls initialise the stream (Randomize), as any Rcpp
  # call would; what is kept is the user's choice of kinds
  restore <- saveRngState()
  on.exit(restore(), add = TRUE)
  env <- globalenv()
  RNGkind("L'Ecuyer-CMRG", "Box-Muller")
  rm(".Random.seed", envir = env)
  tr <- startTestTransport()
  on.exit(closeTestTransport(tr), add = TRUE, after = FALSE)
  expect_identical(RNGkind()[1:2], c("L'Ecuyer-CMRG", "Box-Muller"))
})

test_that("the viewer sees the user's seed as it was before the start", {
  restore <- saveRngState()
  on.exit(restore(), add = TRUE)
  env <- globalenv()
  set.seed(1)
  userSeed <- get(".Random.seed", envir = env)
  seen <- new.env()
  old <- options(viewer = function(url) {
    seen$seed <- get(".Random.seed", envir = env)
    set.seed(999)
  })
  on.exit(options(old), add = TRUE)
  go <- igvShiny::parseAndValidateGenomeSpec("hg38", initialLocus = "chr1:1-20000")
  tr <- igvR:::.startTransport(go, open = TRUE)
  on.exit(closeTestTransport(tr), add = TRUE, after = FALSE)
  expect_identical(seen$seed, userSeed)
})

test_that("the widget fills the page width", {
  spec <- igvShiny::parseAndValidateGenomeSpec("hg38", initialLocus = "all")
  tr <- igvR:::.startTransport(spec)
  on.exit(tr$close(), add = TRUE)
  html <- paste(readLines(file.path(tr$site, "index.html"), warn = FALSE), collapse = "\n")
  expect_match(html, "id=\"igvR\"[^>]*style=\"width:100%;height:600px;\"")
})
