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
  # a lib dependency is served through /lib
  expect_identical(curlStatus(paste0(tr$url, "lib/htmlwidgets-1.6.4/htmlwidgets.js")),
                   "200")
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
  expect_identical(curlStatus(paste0(tr$url, "lib/htmlwidgets-1.6.4/htmlwidgets.js"),
      c("-H", shQuote("Host: evil.example"))), "403")
})

test_that("requests without (or with a wrong) token get 403", {
  tr <- startTestTransport()
  on.exit(closeTestTransport(tr))
  base <- sprintf("http://127.0.0.1:%d", tr$port)
  expect_identical(curlStatus(paste0(base, "/")), "403")
  expect_identical(curlStatus(file.path(base, "tracks", "x")), "403")
  expect_identical(curlStatus(file.path(base, "shim.js")), "403")
  expect_identical(curlStatus(file.path(base, "lib", "htmlwidgets-1.6.4", "htmlwidgets.js")),
                   "403")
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

# (httpuv::randomPort() itself draws from R's RNG, so .Random.seed moves anyway)
test_that("token comes from a CSPRNG, not from R's RNG: set.seed does not fix it", {
  set.seed(1)
  tr1 <- startTestTransport()
  on.exit(closeTestTransport(tr1))
  set.seed(1)
  tr2 <- startTestTransport()
  on.exit(closeTestTransport(tr2), add = TRUE)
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
  local_mocked_bindings(BrowserViz = function(...) stop("constructor stub"))
  st$quiet <- TRUE
  expect_error(suppressMessages(igvR(quiet = FALSE)), "constructor stub")
  expect_false(st$quiet)
  expect_error(igvR(quiet = TRUE), "constructor stub")
  expect_true(st$quiet)
})
