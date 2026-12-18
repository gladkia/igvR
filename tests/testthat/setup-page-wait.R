# setGenome() waits up to getOption("igvR.pageWait", 10) s for a page that
# has never connected (IGVS-57). Most tests have no page at all, so the
# wait is off here; the test of the wait itself turns it back on.
options(igvR.pageWait = 0)
# The viewer fallback for a page that ignores "navigate" (Positron) is off
# by default too: most test pages are websocket clients that never leave.
# The fallback tests set igvR.navWait themselves.
options(igvR.navWait = Inf)
