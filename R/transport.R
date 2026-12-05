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
#   * Each transport serves tracks only from its own subdirectory
#     igvShiny::get_tracks_dir()/<token>/, removed on close.
#   * Request paths are percent-decoded to a fixed point and rejected
#     (400) if any segment is ".", ".." or contains a backslash; the
#     resolved file must stay inside the route's base directory
#     (checked again after normalizePath), otherwise 404.

#----------------------------------------------------------------------------------------------------
# internal logging state and .log(): same behaviour as BrowserViz's
# internal log() (0 args: nothing; 1 arg: print; >1 args with a character
# first argument: printf), gated on a package-local quiet flag.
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
# available (the BrowserViz authors' machine, or an interactive session).
# Single place where the BrowserViz helper is still referenced.
.browserAvailableForTesting <- function() {
    BrowserViz::webBrowserAvailableForTesting()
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
.transportRelocateFiles <- function(message, tracksRoot, tracksDir) {
    if (is.list(message)) {
        for (nm in names(message)) {
            v <- message[[nm]]
            if (is.character(v) && length(v) == 1L && grepl("^tracks/", v)) {
                src <- file.path(tracksRoot, basename(v))
                dst <- file.path(tracksDir, basename(v))
                if (file.exists(src) && !file.exists(dst))
                    file.rename(src, dst)
            } else if (is.list(v)) {
                message[[nm]] <- .transportRelocateFiles(v, tracksRoot, tracksDir)
            }
        }
    }
    message
} # .transportRelocateFiles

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
    # cryptographic RNG: R's sample() would make the token reproducible
    # after a user's set.seed() and would advance the user's RNG stream
    self$token <- paste(as.character(openssl::rand_bytes(20L)), collapse = "")
    self$tracksRoot <- igvShiny::get_tracks_dir()
    self$tracksDir <- file.path(self$tracksRoot, self$token)
    dir.create(self$tracksDir, recursive = TRUE)
    self$ws <- NULL
    self$outbox <- list()
    self$inputs <- new.env(parent = emptyenv())
    self$dataObjs <- new.env(parent = emptyenv())
    self$sessionEndCallbacks <- list()
    self$closed <- FALSE

    # the stand-in for a Shiny session: igvShiny senders and loadTrack()
    # use sendCustomMessage, .trackFile (which skips the onSessionEnded
    # hook when absent -- we provide it), and serveLocalFile which needs
    # registerDataObj.
    session <- new.env(parent = emptyenv())
    session$userData <- new.env(parent = emptyenv())
    session$ns <- function(x) x
    session$sendCustomMessage <- function(type, message) {
        message <- .transportRelocateFiles(message, self$tracksRoot, self$tracksDir)
        frame <- as.character(jsonlite::toJSON(
            list(type = type, message = message), auto_unbox = TRUE,
            null = "null", na = "null", dataframe = "columns", digits = NA,
            force = TRUE, rownames = FALSE))
        if (is.null(self$ws)) {
            self$outbox[[length(self$outbox) + 1L]] <- frame
        } else {
            self$ws$send(frame)
        }
        invisible(NULL)
    }
    session$registerDataObj <- function(name, data, filterFunc) {
        assign(name, list(data = data, filterFunc = filterFunc),
               envir = self$dataObjs)
        sprintf("/%s/dataobj/%s", self$token, name)
    }
    session$onSessionEnded <- function(callback) {
        self$sessionEndCallbacks[[length(self$sessionEndCallbacks) + 1L]] <- callback
        invisible(NULL)
    }
    self$session <- session

    self$port <- httpuv::randomPort()
    port <- self$port
    token <- self$token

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

    self$server <- httpuv::startServer("127.0.0.1", port, list(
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
                return(serveFile(self$tracksDir, substring(path, 8L)))
            }
            if (startsWith(path, "/dataobj/")) {
                name <- substring(path, 10L)
                if (!exists(name, envir = self$dataObjs, inherits = FALSE))
                    return(.transportTextResponse(404L, "not found"))
                obj <- get(name, envir = self$dataObjs)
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
            self$ws <- ws
            for (frame in self$outbox) ws$send(frame)
            self$outbox <- list()
            ws$onMessage(function(binary, text) {
                msg <- jsonlite::fromJSON(text, simplifyVector = TRUE)
                assign(msg$name, msg$value, envir = self$inputs)
            })
            ws$onClose(function() self$ws <- NULL)
        }
    ))

    self$url <- sprintf("http://127.0.0.1:%d/%s/", port, token)

    self$close <- function() {
        if (self$closed)
            return(invisible(NULL))
        self$closed <- TRUE
        for (cb in self$sessionEndCallbacks)
            try(cb(), silent = TRUE)
        try(httpuv::stopServer(self$server), silent = TRUE)
        unlink(self$site, recursive = TRUE)
        unlink(self$tracksDir, recursive = TRUE)
        invisible(NULL)
    }

    # safety net: stop the server and remove the per-object directories
    # if the transport is garbage-collected or R exits without close().
    srv <- self$server
    site <- self$site
    tracksDir <- self$tracksDir
    reg.finalizer(self, function(e) {
        if (!isTRUE(e$closed)) {
            try(httpuv::stopServer(srv), silent = TRUE)
            unlink(site, recursive = TRUE)
            unlink(tracksDir, recursive = TRUE)
        }
    }, onexit = TRUE)

    started <- TRUE
    if (open) {
        viewer <- getOption("viewer", utils::browseURL)
        viewer(self$url)
    }
    self
} # .startTransport

#----------------------------------------------------------------------------------------------------
# block (with timeout) until the page has sent input `name`; pumps
# httpuv::service() so the server keeps running while the console waits.
# Never an infinite loop: errors after `timeout` seconds.
.waitForInput <- function(tr, name, timeout = getOption("igvR.timeout", 30)) {
    deadline <- Sys.time() + timeout
    while (!exists(name, envir = tr$inputs, inherits = FALSE)) {
        if (Sys.time() > deadline)
            stop(sprintf("timed out after %ss waiting for input '%s'",
                         timeout, name))
        httpuv::service(50)
    }
    get(name, envir = tr$inputs)
} # .waitForInput
