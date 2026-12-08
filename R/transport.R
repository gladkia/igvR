# transport.R -- internal igvShiny-widget transport (M2 stage 1).
# Nothing in this file is exported. It graduates inst/prototype into the
# package: an httpuv server on a random port bound to 127.0.0.1 serves the
# igvShiny htmlwidget page plus a small JS shim (inst/transport/shim.js)
# that stands in for Shiny over one WebSocket.
#
# Security model (all checks live in small helpers so they can be tested
# and audited in one place):
#   * Host header must be 127.0.0.1:<port> or localhost:<port> on EVERY
#     request. There are no httpuv staticPaths: /, /lib and /tracks are
#     all served through the `call` handler, so no route bypasses the
#     check. WebSocket upgrades are checked in `onHeaders` (and again in
#     `onWSOpen`, which closes the socket if the check fails).
#   * Origin header on the WebSocket upgrade must be
#     http://127.0.0.1:<port> or http://localhost:<port>.
#   * A random per-session token is part of the page URL
#     (http://127.0.0.1:<port>/<token>/) and therefore of the WebSocket
#     URL. HTTP/ws requests must carry it either as the first path
#     segment or as a ?token=<token> query parameter; otherwise 403.
#     Page requests are redirected (302) to the canonical /<token>/ URL
#     so relative resource URLs carry the token too.
#   * Each transport serves tracks only from its own subdirectory
#     igvShiny::get_tracks_dir()/<token>/, removed on close.
#   * Request paths are percent-decoded to a fixed point and rejected
#     (400) if any segment is ".", ".." or contains a backslash; the
#     resolved file must stay inside the route's base directory
#     (checked again after normalizePath), otherwise 404.

#----------------------------------------------------------------------------------------------------
# internal logging state and .log(): 0 args: nothing; 1 arg: print;
# >1 args with a character first argument: printf. Gated on a
# package-local quiet flag.
.igvR.logState <- new.env(parent = emptyenv())
.igvR.logState$quiet <- TRUE

.log <- function(...) {
    if (!.igvR.logState$quiet) {
        params <- list(...)
        arg.count <- length(params)
        if (arg.count == 0)
            return(invisible())
        if (arg.count == 1) {
            print(params[[1]])
            return(invisible())
        }
        if (arg.count > 1 && is.character(params[[1]])) {
            print(noquote(sprintf(...)))
        }
    }
} # .log

#----------------------------------------------------------------------------------------------------
# test guard: browser-dependent tests run only where a browser is
# available (the original BrowserViz authors' machine, or an interactive
# session). Same meaning as BrowserViz::webBrowserAvailableForTesting,
# which this replaces (M2 stage 7): BrowserViz is no longer a dependency.
.browserAvailableForTesting <- function() {
    authorsDevelopmentMachine <- grepl("hagfish", Sys.info()["nodename"])
    interactiveUse <- interactive()
    authorsDevelopmentMachine || interactiveUse
} # .browserAvailableForTesting

#----------------------------------------------------------------------------------------------------
# security helpers. Each takes plain values so tests (and mutation
# checks) can exercise them in isolation.

# Host and Origin are compared case-insensitively (RFC 7230 5.4, RFC 6454 4).
.transportHostOk <- function(host, port) {
    isTRUE(tolower(host) %in% c(sprintf("127.0.0.1:%d", port), sprintf("localhost:%d", port)))
} # .transportHostOk

.transportOriginOk <- function(origin, port) {
    isTRUE(tolower(origin) %in% c(sprintf("http://127.0.0.1:%d", port),
                         sprintf("http://localhost:%d", port)))
} # .transportOriginOk

# token presented by a request: ?token= query parameter, or first path segment
.transportRequestToken <- function(req) {
    qs <- req$QUERY_STRING
    if (!is.null(qs) && nzchar(qs)) {
        qs <- sub("^\\?", "", qs)
        m <- regmatches(qs, regexec("(^|&)token=([A-Za-z0-9]+)(&|$)", qs))[[1]]
        if (length(m) == 4L)
            return(m[3])
    }
    p <- req$PATH_INFO
    if (!is.null(p)) {
        m <- regmatches(p, regexec("^/([A-Za-z0-9]+)(/|$)", p))[[1]]
        if (length(m) == 3L)
            return(m[2])
    }
    NULL
} # .transportRequestToken

.transportTokenOk <- function(req, token) {
    identical(.transportRequestToken(req), token)
} # .transportTokenOk

# Decode a raw request path to a fixed point and split it into safe
# segments. Returns NULL (-> 400) for traversal attempts: "..", ".",
# backslashes, or anything that decodes to them (%2e%2e, %252e%252e, ...).
.transportSafeSegments <- function(rawPath) {
    path <- rawPath
    repeat {
        decoded <- utils::URLdecode(path)
        if (identical(decoded, path))
            break
        path <- decoded
    }
    if (grepl("\\", path, fixed = TRUE))
        return(NULL)
    segments <- strsplit(path, "/", fixed = TRUE)[[1]]
    segments <- segments[nzchar(segments)]
    if (any(segments %in% c(".", "..")))
        return(NULL)
    segments
} # .transportSafeSegments

# resolve safe segments under a base directory; NULL (-> 404) when the
# target escapes the base, does not exist, or is not a regular file.
.transportResolveFile <- function(baseDir, segments) {
    if (length(segments) == 0L)
        return(NULL)
    base <- normalizePath(baseDir, winslash = "/", mustWork = TRUE)
    target <- normalizePath(file.path(base, paste(segments, collapse = "/")),
                            winslash = "/", mustWork = FALSE)
    if (!startsWith(target, paste0(base, "/")))
        return(NULL)
    if (!file.exists(target) || dir.exists(target))
        return(NULL)
    target
} # .transportResolveFile

.transportContentType <- function(path) {
    ext <- tolower(tools::file_ext(path))
    types <- c(html = "text/html; charset=utf-8",
               js = "application/javascript; charset=utf-8",
               css = "text/css; charset=utf-8",
               json = "application/json",
               yaml = "text/yaml; charset=utf-8",
               png = "image/png",
               svg = "image/svg+xml",
               gif = "image/gif",
               ico = "image/x-icon",
               map = "application/json",
               bed = "text/plain; charset=utf-8",
               bedgraph = "text/plain; charset=utf-8",
               txt = "text/plain; charset=utf-8")
    if (ext %in% names(types)) unname(types[ext]) else "application/octet-stream"
} # .transportContentType

.transportFileResponse <- function(path, status = 200L) {
    list(status = status,
         headers = list("Content-Type" = .transportContentType(path),
                        "Content-Length" = as.character(file.info(path)$size)),
         body = readBin(path, "raw", n = file.info(path)$size))
} # .transportFileResponse

.transportTextResponse <- function(status, text) {
    list(status = status,
         headers = list("Content-Type" = "text/plain; charset=utf-8"),
         body = text)
} # .transportTextResponse

#----------------------------------------------------------------------------------------------------
# move files an igvShiny track builder wrote into the shared tracks root
# into this transport's own subdirectory, so one object can never serve
# another object's files. Payload values look like "tracks/<basename>".
# igv.js derives sidecar URLs from the named file (e.g. <bam URL>.bai for
# an in-memory BAM track), so a "<name>.bai" sidecar moves with the BAM
# even though the payload never mentions it. A failed rename is an error:
# sending the unchanged payload would 404 on the private /tracks/ route.
# Only the fields igvShiny's builders use for a file go through this
# (.transportFileFields): a track NAME such as "tracks/sample" is data.
# tracksRoots: where a builder may have written, first match wins; a
# function is called only when a file has to be found, so an unusable
# TRACKS_DIR cannot break messages that carry no file. The caller puts
# igvShiny's CURRENT root before the one at creation, since TRACKS_DIR can
# change after the transport started. A named file found in none of them
# (nor already in tracksDir) is an error, not a silent 404.
# builder-written fields, then the url fields of the remote loaders (bam,
# cram, index, dataURL, indexURL): there a "tracks/..." value is one a user
# typed, which the transport refuses (see .transportRelocateFiles)
.transportFileFields <- c("bedFilepath", "bedpeFilepath", "vcfDataFilepath",
                          "gwasDataFilepath", "bamDataFilepath", "filePath",
                          "url", "dataUrl",
                          "bam", "cram", "index", "dataURL", "indexURL")

# owned(src): TRUE for a file an igvShiny builder wrote for this session
# (its registry); only those are moved. Any other "tracks/..." file -- one a
# user put into TRACKS_DIR and named by an app-relative url -- is an error:
# moving it takes it from other widgets (and close deletes it), a copy goes
# stale when the user replaces the file. Use an http(s) url or a local-file
# track instead.
.transportRelocateFiles <- function(message, tracksRoots, tracksDir,
                                    owned = function(src) TRUE) {
    if (is.list(message)) {
        for (nm in names(message)) {
            v <- message[[nm]]
            if (nm %in% .transportFileFields && is.character(v) &&
                length(v) == 1L && grepl("^tracks/", v)) {
                if (is.function(tracksRoots))
                    tracksRoots <- tracksRoots()
                fname <- basename(v)
                targets <- c(fname, paste0(fname, ".bai"))
                for (i in seq_along(targets)) {
                    dst <- file.path(tracksDir, targets[i])
                    if (file.exists(dst))
                        next
                    srcs <- file.path(tracksRoots, targets[i])
                    src <- srcs[file.exists(srcs)][1]
                    if (is.na(src)) {
                        if (i == 1L)
                            stop(sprintf("track file '%s' not found in %s",
                                         fname, toString(tracksRoots)))
                        next   # no sidecar: fine
                    }
                    if (!owned(src)) {
                        if (i == 1L)
                            stop(sprintf(paste0("app-relative url '%s' is not supported on ",
                                                "the widget transport: give an http(s) url ",
                                                "or a local-file track"), v), call. = FALSE)
                        next   # unregistered sidecar: leave it
                    }
                    if (!file.rename(src, dst))
                        stop(sprintf("cannot move track file '%s' into '%s'",
                                     src, tracksDir))
                }
            } else if (is.list(v)) {
                message[[nm]] <- .transportRelocateFiles(v, tracksRoots, tracksDir, owned)
            }
        }
    }
    message
} # .transportRelocateFiles

#----------------------------------------------------------------------------------------------------
# genome files for a custom localFiles genome: igvShiny::igvShiny(), with
# no Shiny session, COPIES fasta, fasta index and annotation into the
# shared tracks root (igvShiny::get_tracks_dir()) and rewrites the widget
# spec to "<tracks dir basename>/<file>". The transport serves /tracks/
# only from its own subdirectory, so those files are copied there (not
# moved: an igvShiny app may still use the shared copy) and the spec is
# pointed at tracks/<file> before the page is written.
# The originals named in genomeOptions are never touched. A missing or
# unmoved copy would 404 in the browser ("Error accessing resource").
.transportRelocateGenomeFiles <- function(widget, tracksRoot, tracksDir) {
    payload <- widget$x
    if (isTRUE(payload$stockGenome) ||
        !identical(payload$dataMode, "localFiles"))
        return(widget)
    # igvShiny names the copies "<basename of its tracks dir>/<file>":
    # "tracks/" by default, something else when TRACKS_DIR is set
    prefixes <- unique(c("tracks/", paste0(basename(tracksRoot), "/")))
    for (nm in c("fasta", "fastaIndex", "annotation")) {
        v <- payload[[nm]]
        if (!is.character(v) || length(v) != 1L || is.na(v) ||
            !any(startsWith(v, prefixes)))
            next
        fname <- basename(v)
        src <- file.path(tracksRoot, fname)
        dst <- file.path(tracksDir, fname)
        if (!file.exists(src))
            stop(sprintf("genome file '%s' not found in the tracks root '%s'",
                         fname, tracksRoot))
        # COPY, never move: the shared copy may belong to an igvShiny app
        # running in the same R session with the same genome
        if (!file.exists(dst) && !file.copy(src, dst))
            stop(sprintf("cannot copy genome file '%s' into '%s'",
                         src, tracksDir))
        # the transport serves this object's files under /<token>/tracks/
        payload[[nm]] <- file.path("tracks", fname)
    }
    widget$x <- payload
    widget
} # .transportRelocateGenomeFiles

#----------------------------------------------------------------------------------------------------
# httpuv app callbacks. Built in their OWN function so their closure
# environment contains only leaf values (conn, site, tracksDir, port,
# token) -- never the transport handle `self`. R closures capture their
# whole defining frame, so defining these inside .startTransport would
# keep `self` alive for as long as httpuv retains the callbacks, and the
# GC finalizer could never collect a running transport.
.transportApp <- function(conn, site, tracksDir, port, token) {
    force(conn)
    force(site)
    force(tracksDir)
    force(port)
    force(token)
    forbidden <- function() .transportTextResponse(403L, "forbidden")

    # request routing after the token check: the token may be the first
    # path segment (page URL form) or a query parameter (bare-route form).
    routePath <- function(req) {
        p <- req$PATH_INFO
        prefix <- paste0("/", token)
        if (identical(p, prefix) || startsWith(p, paste0(prefix, "/")))
            substring(p, nchar(prefix) + 1L)
        else
            p
    }

    serveFile <- function(baseDir, rawPath) {
        segments <- .transportSafeSegments(rawPath)
        if (is.null(segments))
            return(.transportTextResponse(400L, "bad path"))
        target <- .transportResolveFile(baseDir, segments)
        if (is.null(target))
            return(.transportTextResponse(404L, "not found"))
        .transportFileResponse(target)
    }

    list(
        # no staticPaths: every request goes through call/onHeaders so
        # the Host check cannot be bypassed.
        onHeaders = function(req) {
            upgrade <- req$HTTP_UPGRADE
            if (!is.null(upgrade) && identical(tolower(upgrade), "websocket")) {
                if (!.transportHostOk(req$HTTP_HOST, port) ||
                    !.transportOriginOk(req$HTTP_ORIGIN, port) ||
                    !.transportTokenOk(req, token))
                    return(forbidden())
            }
            NULL
        },
        call = function(req) {
            if (!.transportHostOk(req$HTTP_HOST, port))
                return(forbidden())
            if (!.transportTokenOk(req, token))
                return(forbidden())
            if (!req$REQUEST_METHOD %in% c("GET", "HEAD"))
                return(.transportTextResponse(405L, "method not allowed"))
            path <- routePath(req)
            if (path %in% c("", "/")) {
                # page requests must end at the canonical /<token>/ URL:
                # relative resource URLs ("shim.js", "lib/...") only carry
                # the token from there. Query-token stays valid for the
                # resources themselves.
                canonical <- sprintf("/%s/", token)
                if (!identical(req$PATH_INFO, canonical))
                    return(list(status = 302L,
                                headers = list(Location = canonical),
                                body = ""))
                return(.transportFileResponse(file.path(site, "index.html")))
            }
            if (path == "/shim.js") {
                return(.transportFileResponse(file.path(site, "shim.js")))
            }
            if (path == "/favicon.ico") {
                return(.transportTextResponse(404L, "not found"))
            }
            if (startsWith(path, "/lib/")) {
                return(serveFile(file.path(site, "lib"), substring(path, 5L)))
            }
            if (startsWith(path, "/tracks/")) {
                return(serveFile(tracksDir, substring(path, 8L)))
            }
            if (startsWith(path, "/dataobj/")) {
                name <- substring(path, 10L)
                if (!exists(name, envir = conn$dataObjs, inherits = FALSE))
                    return(.transportTextResponse(404L, "not found"))
                obj <- get(name, envir = conn$dataObjs)
                response <- obj$filterFunc(obj$data, req)
                # normalise shiny::httpResponse-style lists for httpuv
                if (is.null(response$body) && !is.null(response$content))
                    response$body <- response$content
                if (!is.null(response$content_type) &&
                    is.null(response$headers[["Content-Type"]]))
                    response$headers[["Content-Type"]] <- response$content_type
                response$content <- NULL
                response$content_type <- NULL
                return(response)
            }
            .transportTextResponse(404L, "not found")
        },
        onWSOpen = function(ws) {
            # httpuv may still open the R-side socket after onHeaders
            # rejected the upgrade; re-check and drop invalid sockets.
            req <- ws$request
            if (!.transportHostOk(req$HTTP_HOST, port) ||
                !.transportOriginOk(req$HTTP_ORIGIN, port) ||
                !.transportTokenOk(req, token)) {
                ws$close()
                return(invisible(NULL))
            }
            conn$ws <- ws
            for (frame in conn$outbox) ws$send(frame)
            conn$outbox <- list()
            ws$onMessage(function(binary, text) {
                msg <- jsonlite::fromJSON(text, simplifyVector = TRUE)
                # the requestId is checked on the unsimplified value:
                # simplifyVector turns [7] into the same R value as 7
                raw <- if (is.character(msg$name) &&
                           grepl(.transportReplyInputs, msg$name[1]))
                    jsonlite::fromJSON(text, simplifyVector = FALSE)$value
                key <- .transportInputName(msg$name, raw, conn$expected)
                if (!is.null(key))
                    assign(key, msg$value, envir = conn$inputs)
            })
            # a replaced socket's close callback can run AFTER its
            # successor connected: clear only if we are still current
            ws$onClose(function() {
                if (identical(conn$ws, ws))
                    conn$ws <- NULL
            })
        }
    )
} # .transportApp

#----------------------------------------------------------------------------------------------------
# the stand-in for a Shiny session: igvShiny senders and loadTrack() use
# sendCustomMessage, .trackFile (registers cleanup with onSessionEnded) and
# serveLocalFile (registerDataObj). Built in its OWN function, like
# .transportApp: igvShiny's cleanup callbacks keep the session, the server
# keeps the callbacks (via conn), so closures defined inside
# .startTransport would keep `self` reachable and the GC finalizer could
# never fire. These closures see only conn and token.
.transportSession <- function(conn, token) {
    force(conn)
    force(token)
    session <- new.env(parent = emptyenv())
    session$userData <- new.env(parent = emptyenv())
    session$ns <- function(x) x
    session$sendCustomMessage <- function(type, message) {
        # current igvShiny root first (TRACKS_DIR may have changed since
        # start), resolved only if a file needs moving; an unusable current
        # root is skipped, not fatal
        roots <- function() {
            current <- tryCatch(igvShiny::get_tracks_dir(), error = function(e) NULL)
            unique(c(current, conn$tracksRoot))
        }
        # the directory entry itself, not its target: a symlink to a
        # registered file is not registered (parent normalized, basename kept)
        entry <- function(x) file.path(normalizePath(dirname(x), mustWork = FALSE), basename(x))
        owned <- function(src) {
            paths <- as.character(session$userData$igvShinyTrackFiles$paths)
            length(paths) > 0L && entry(src) %in% entry(paths)
        }
        message <- .transportRelocateFiles(message, roots, conn$tracksDir, owned)
        # json_verbatim, as in Shiny's own sender: igvShiny's inline-table
        # payloads are jsonlite "json" strings that must go out unencoded
        frame <- as.character(jsonlite::toJSON(
            list(type = type, message = message), auto_unbox = TRUE,
            json_verbatim = TRUE,
            null = "null", na = "null", dataframe = "columns", digits = NA,
            force = TRUE, rownames = FALSE))
        if (is.null(conn$ws)) {
            conn$outbox[[length(conn$outbox) + 1L]] <- frame
        } else {
            conn$ws$send(frame)
        }
        invisible(NULL)
    }
    session$registerDataObj <- function(name, data, filterFunc) {
        assign(name, list(data = data, filterFunc = filterFunc),
               envir = conn$dataObjs)
        sprintf("/%s/dataobj/%s", token, name)
    }
    session$onSessionEnded <- function(callback) {
        conn$sessionEndCallbacks[[length(conn$sessionEndCallbacks) + 1L]] <- callback
        invisible(NULL)
    }
    session
} # .transportSession

#----------------------------------------------------------------------------------------------------
# GC safety-net finalizer. Built in its OWN function for the same reason
# as .transportApp: R's finalizer registry is a GC root, so a finalizer
# closure defined inside .startTransport would capture that frame (which
# contains `self`) and keep the handle alive forever -- the finalizer
# could never fire. This closure sees only leaf values.
.transportFinalizer <- function(conn, srv, site, tracksDir) {
    force(conn)
    force(srv)
    force(site)
    force(tracksDir)
    function(e) {
        if (!isTRUE(conn$closed)) {
            conn$closed <- TRUE
            for (cb in conn$sessionEndCallbacks)
                try(cb(), silent = TRUE)
            try(httpuv::stopServer(srv), silent = TRUE)
            unlink(site, recursive = TRUE)
            unlink(tracksDir, recursive = TRUE)
        }
    }
} # .transportFinalizer

#----------------------------------------------------------------------------------------------------
# Switch to igvR's own RNG stream (#74); the returned function switches
# back. httpuv draws from R's RNG (randomPort()) and creates .Random.seed
# (startServer()): on the user's stream that would shift the results of a
# script seeded with set.seed(). Merely restoring the user's seed is not
# enough - every start would then replay the same port sequence - so igvR
# keeps a private seed that only its own draws advance (as
# shiny::withPrivateSeed does), seeded from OpenSSL (.newPrivateSeed).
.privateSeed <- new.env(parent = emptyenv())

# A fresh private seed: Mersenne-Twister, Inversion, Rejection (kind code
# 10403), mti = 624 so the first draw regenerates the state, from OpenSSL
# bytes. Not set.seed() and not a removed .Random.seed: both make R run
# RNG_Init, which drops the user's cached Box-Muller normal (kept outside
# .Random.seed), so the user's next rnorm() would change.
.newPrivateSeed <- function() {
    c(10403L, 624L,
      readBin(openssl::rand_bytes(4L * 624L), "integer", n = 624L))
} # .newPrivateSeed

.enterPrivateSeed <- function() {
    env <- globalenv()
    hadUser <- exists(".Random.seed", envir = env, inherits = FALSE)
    userSeed <- if (hadUser) get(".Random.seed", envir = env, inherits = FALSE)
    # with a user seed its first element restores the RNG kinds; without
    # one the kinds live only in R's C state, which the private seed
    # overwrites, so they are put back explicitly on the way out
    userKinds <- if (!hadUser) RNGkind()
    if (is.null(.privateSeed$seed))
        .privateSeed$seed <- .newPrivateSeed()
    assign(".Random.seed", .privateSeed$seed, envir = env)
    state <- new.env(parent = emptyenv())
    state$left <- FALSE
    function() {
        if (state$left) return(invisible())
        state$left <- TRUE
        .privateSeed$seed <- get0(".Random.seed", envir = env, inherits = FALSE)
        if (hadUser) {
            assign(".Random.seed", userSeed, envir = env)
        } else {
            # RNGkind() re-initializes and creates a seed; drop it after
            suppressWarnings(do.call(RNGkind, as.list(userKinds)))
            rm(".Random.seed", envir = env)
        }
    }
} # .enterPrivateSeed

#----------------------------------------------------------------------------------------------------
# Start a widget transport. Internal; not wired into igvR() in this stage.
#
# genomeOptions: output of igvShiny::parseAndValidateGenomeSpec()
# returns an environment with:
#   $port, $token, $url, $session (the stand-in Shiny session),
#   $inputs (environment of received input values), $close()
.startTransport <- function(genomeOptions,
                            id = "igvR",
                            title = "igvR",
                            open = FALSE,
                            shimFile = system.file(package = "igvR",
                                                   "transport", "shim.js")) {
    # the whole start runs on igvR's own RNG stream, so the user's
    # set.seed() stream is left as it was (#74)
    leavePrivateSeed <- .enterPrivateSeed()
    on.exit(leavePrivateSeed(), add = TRUE)
    stopifnot(file.exists(shimFile))
    widget <- igvShiny::igvShiny(genomeOptions, elementId = id, height = "600px")

    # page + widget dependencies (htmlwidgets.js, igv.min.js, igvShiny.js)
    # under lib/; selfcontained = FALSE needs no pandoc. Everything the
    # page loads is served from this local server: no CDN URLs.
    self <- new.env(parent = emptyenv())
    self$tracksDir <- NULL
    site <- tempfile("igvR-transport-")
    dir.create(site)
    # until the server is up, a failure anywhere below must not leak
    # the site directory (nor the tracks subdirectory, once created)
    started <- FALSE
    on.exit(if (!started) unlink(c(site, self$tracksDir), recursive = TRUE),
            add = TRUE)
    # cryptographic RNG: R's sample() would make the token reproducible
    # after a user's set.seed() and would advance the user's RNG stream
    self$token <- paste(as.character(openssl::rand_bytes(20L)), collapse = "")
    self$tracksRoot <- igvShiny::get_tracks_dir()
    self$tracksDir <- file.path(self$tracksRoot, self$token)
    dir.create(self$tracksDir, recursive = TRUE)
    # igvShiny() copied the custom localFiles genome into the shared
    # tracks root; copy them into this object's own directory
    # BEFORE saveWidget writes the spec, or the page would 404 on them.
    widget <- .transportRelocateGenomeFiles(widget, self$tracksRoot,
                                            self$tracksDir)
    page <- file.path(site, "index.html")
    htmlwidgets::saveWidget(widget, page, selfcontained = FALSE,
                            libdir = "lib", title = title)
    file.copy(shimFile, file.path(site, "shim.js"))
    html <- readLines(page, warn = FALSE)
    # the shim must define window.Shiny before igvShiny.js registers handlers
    head <- grep("<head>", html, fixed = TRUE)[1]
    html <- append(html, '<script src="shim.js"></script>', after = head)
    writeLines(html, page)

    self$id <- id
    self$site <- site
    self$closed <- FALSE
    self$port <- httpuv::randomPort()

    # live connection state, shared by the session stand-in and the
    # httpuv callbacks (which must never capture `self` -- see
    # .transportApp above for why).
    conn <- new.env(parent = emptyenv())
    conn$ws <- NULL
    conn$outbox <- list()
    conn$tracksRoot <- self$tracksRoot
    conn$tracksDir <- self$tracksDir
    conn$dataObjs <- new.env(parent = emptyenv())
    conn$inputs <- new.env(parent = emptyenv())
    conn$expected <- new.env(parent = emptyenv())
    conn$sessionEndCallbacks <- list()
    conn$closed <- FALSE

    session <- .transportSession(conn, self$token)
    self$session <- session
    # read-side aliases: inputs / dataObjs are environments shared with conn
    self$inputs <- conn$inputs
    self$expected <- conn$expected
    self$dataObjs <- conn$dataObjs
    # read-only accessors for the live connection state (tests use these;
    # plain fields would go stale -- the callbacks only update `conn`)
    self$getWs <- function() conn$ws
    self$getOutbox <- function() conn$outbox

    self$server <- httpuv::startServer("127.0.0.1", self$port,
        .transportApp(conn, site, self$tracksDir, self$port, self$token))

    self$url <- sprintf("http://127.0.0.1:%d/%s/", self$port, self$token)

    self$close <- function() {
        if (conn$closed)
            return(invisible(NULL))
        conn$closed <- TRUE
        self$closed <- TRUE
        for (cb in conn$sessionEndCallbacks)
            try(cb(), silent = TRUE)
        try(httpuv::stopServer(self$server), silent = TRUE)
        unlink(self$site, recursive = TRUE)
        unlink(self$tracksDir, recursive = TRUE)
        invisible(NULL)
    }

    # safety net: stop the server and remove the per-object directories
    # if the transport is garbage-collected or R exits without close().
    # Works because nothing retained by httpuv or by the finalizer
    # registry points back at `self` (see .transportApp/.transportFinalizer,
    # which force() their arguments: an unforced `self$...` promise would
    # keep this frame, and so `self`, alive for as long as the server runs).
    reg.finalizer(self,
                  .transportFinalizer(conn, self$server, site, self$tracksDir),
                  onexit = TRUE)

    started <- TRUE
    # the viewer is user code: it runs on the user's stream, so it can
    # neither consume nor reseed igvR's, and a transport it starts gets
    # a fresh private scope
    leavePrivateSeed()
    if (open) {
        viewer <- getOption("viewer", utils::browseURL)
        # a throwing or interrupted viewer must not leak a running server
        # with no handle. Errors: tryCatch, so a condition the viewer only
        # signals (and recovers from) does not close the transport;
        # interrupts: a calling handler, so the interrupt itself propagates.
        tryCatch(withCallingHandlers(viewer(self$url),
                                     interrupt = function(e) self$close()),
                 error = function(e) {
                     self$close()
                     stop(e)
                 })
    }
    self
} # .startTransport

#----------------------------------------------------------------------------------------------------
# igvShiny's correlated replies ({requestId, ...} on one of these inputs) are
# kept under "<name>#<requestId>", so two replies on the same input do not
# overwrite each other, and only while a request registered that key in
# `expected` (.igvShinyRequest). Anything else on these inputs - a late or
# unsolicited reply, a missing, misspelled or non-integer requestId - is
# dropped (NULL). Other inputs keep one slot per name.
.transportReplyInputs <- "^(currentGenomicRegionReply|trackNamesReply|svgReply)[.]"

# `value` is the reply as decoded without simplification (a JSON array is
# a list, never a numeric vector).
.transportInputName <- function(name, value, expected) {
    if (!grepl(.transportReplyInputs, name))
        return(name)
    # [[ matches exactly; $ would accept a field named requestIdentifier
    id <- if (is.list(value) && "requestId" %in% names(value)) value[["requestId"]]
    if (!is.numeric(id) || length(id) != 1L || !is.finite(id) ||
        id != round(id) || abs(id) > .Machine$integer.max)
        return(NULL)
    key <- sprintf("%s#%d", name, as.integer(id))
    if (exists(key, envir = expected, inherits = FALSE)) key else NULL
} # .transportInputName

#----------------------------------------------------------------------------------------------------
# block (with timeout) until the page has sent input `name`; pumps
# httpuv::service() so the server keeps running while the console waits.
# Never an infinite loop: errors after `timeout` seconds.
.waitForInput <- function(tr, name, timeout = getOption("igvR.timeout", 30)) {
    if (!is.numeric(timeout) || length(timeout) != 1L || is.na(timeout) ||
        !is.finite(timeout) || timeout < 0)
        stop("'timeout' must be a finite, non-negative numeric scalar")
    deadline <- Sys.time() + timeout
    while (!exists(name, envir = tr$inputs, inherits = FALSE)) {
        if (Sys.time() > deadline)
            stop(sprintf("timed out after %ss waiting for input '%s'",
                         timeout, name))
        httpuv::service(50)
    }
    get(name, envir = tr$inputs)
} # .waitForInput
