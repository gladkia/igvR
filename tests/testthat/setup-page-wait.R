# setGenome() waits up to getOption("igvR.pageWait", 10) s for a page that
# has never connected (IGVS-57). Most tests have no page at all, so the
# wait is off here; the test of the wait itself turns it back on.
options(igvR.pageWait = 0)
