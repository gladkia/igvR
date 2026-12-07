# One live R session for the film: runs <queue>/cmd-NNN.R in order, like a person typing at
# the console, and appends the console transcript to <queue>/console.txt (the stage page shows it).
# igvR's viewer is replaced by a file: <queue>/url.txt holds the page R wants open; the stage loads it.
# Between commands it pumps httpuv, so the open page keeps its WebSocket.
#   Rscript driver.R <queue dir>      (FILM_LIB = library with igvR + igvShiny under test)
local({   # the driver's own variables stay out of globalenv, where the film's commands run (n <- 20)
args <- commandArgs(TRUE)
Q <- normalizePath(args[1])
.libPaths(c(Sys.getenv("FILM_LIB"), .libPaths()))
options(keep.source = TRUE, width = 64, igvR.timeout = 90,
        viewer = function(url) {
            writeLines(url, file.path(Q, "url.tmp"))
            file.rename(file.path(Q, "url.tmp"), file.path(Q, "url.txt"))
        })
con <- file(file.path(Q, "console.txt"), "a")
n <- 1L
repeat {
    f <- file.path(Q, sprintf("cmd-%03d.R", n))
    if (!file.exists(f)) { httpuv::service(100); next }
    sink(con); sink(con, type = "message")
    ok <- tryCatch({
        source(f, echo = TRUE, print.eval = TRUE, max.deparse.length = Inf, spaced = TRUE,
               prompt.echo = "> ", continue.echo = "+ ", local = globalenv())
        TRUE
    }, error = function(e) { message("Error: ", conditionMessage(e)); FALSE })
    sink(type = "message"); sink()
    flush(con)
    writeLines(if (ok) "ok" else "error", file.path(Q, sprintf("done-%03d", n)))
    n <- n + 1L
}
})
