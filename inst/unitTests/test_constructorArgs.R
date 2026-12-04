library(RUnit)
library(BrowserViz)
#----------------------------------------------------------------------------------------------------
# browser-free tests for the constructor arguments added for github issue #4:
#
#   openBrowser        FALSE -> do not call browseURL(); report the URL with message()
#   connectionTimeout  finite seconds -> stop waiting, stop the httpuv server (free the
#                      port), and raise an error mentioning the URL
#
# unlike test_BrowserViz.R these tests need no web browser and are NOT gated on
# webBrowserAvailableForTesting(): they exercise the failure path where no browser
# ever connects, which is exactly the firewalled-remote-server scenario of issue #4.
#----------------------------------------------------------------------------------------------------
browserVizBrowserFile <- system.file(package="BrowserViz", "browserCode", "dist", "bvDemoApp.html")
# a single port, deliberately outside the default 10000:10100 and test_BrowserViz.R's 12000:12012
TEST_PORT <- 12345L
#----------------------------------------------------------------------------------------------------
runTests <- function()
{
   test_openBrowserFalse_timesOut_andFreesPort()
}
#----------------------------------------------------------------------------------------------------
test_openBrowserFalse_timesOut_andFreesPort <- function()
{
   message(sprintf("--- test_openBrowserFalse_timesOut_andFreesPort"))

   checkTrue(file.exists(browserVizBrowserFile))

      # trap any attempt to launch a browser: browseURL is imported into the
      # BrowserViz namespace's imports environment from utils, so rebind it
      # there for the duration of this test (restore afterwards, even on failure)
   ns <- parent.env(asNamespace("BrowserViz"))   # the imports:BrowserViz environment
   original.browseURL <- get("browseURL", envir=ns)
   browseURL.calls <- 0L
   spy <- function(...) {
      browseURL.calls <<- browseURL.calls + 1L
      invisible(NULL)
      }
   unlockBinding("browseURL", ns)
   assign("browseURL", spy, envir=ns)
   on.exit({
      assign("browseURL", original.browseURL, envir=ns)
      lockBinding("browseURL", ns)
      }, add=TRUE)

      # capture stderr: with openBrowser=FALSE the constructor must report the
      # URL via message() instead of launching a browser
   stderr.capture <- textConnection("stderr.lines", open="w", local=TRUE)
   sink(stderr.capture, type="message")
   on.exit(sink(type="message"), add=TRUE)

   attempt <- function()
      BrowserViz(portRange=TEST_PORT,
                 browserFile=browserVizBrowserFile,
                 quiet=TRUE,
                 openBrowser=FALSE,
                 connectionTimeout=1)

   startTime <- Sys.time()
   err <- tryCatch(attempt(), error=function(e) e)
   elapsed <- as.numeric(difftime(Sys.time(), startTime, units="secs"))

   sink(type="message")
   close(stderr.capture)
   captured <- paste(stderr.lines, collapse="\n")

      # (a) browseURL was never called
   checkEquals(browseURL.calls, 0L)

      # the URL was reported via message()
   expectedURL <- sprintf("http://localhost:%d", TEST_PORT)
   checkTrue(grepl(expectedURL, captured, fixed=TRUE))

      # (b) the constructor failed, the error mentions the URL, and it timed
      #     out rather than hanging (allow generous slack for CI machines)
   checkTrue(inherits(err, "error"))
   checkTrue(grepl(expectedURL, conditionMessage(err), fixed=TRUE))
   checkTrue(grepl("connectionTimeout", conditionMessage(err), fixed=TRUE))
   checkTrue(elapsed < 30)
   message(sprintf("    constructor timed out after %.1f seconds as expected", elapsed))

      # (c) the port is free again: the httpuv server was stopped on timeout,
      #     so an identical second call binds the SAME port (if the first
      #     server had leaked, the constructor would skip to TEST_PORT+1 and
      #     the error would mention that port instead)
   stderr.capture2 <- textConnection("stderr.lines2", open="w", local=TRUE)
   sink(stderr.capture2, type="message")
   err2 <- tryCatch(attempt(), error=function(e) e)
   sink(type="message")
   close(stderr.capture2)
   captured2 <- paste(stderr.lines2, collapse="\n")

   checkEquals(browseURL.calls, 0L)
   checkTrue(inherits(err2, "error"))
   checkTrue(grepl(expectedURL, conditionMessage(err2), fixed=TRUE))
   checkTrue(grepl(expectedURL, captured2, fixed=TRUE))

      # belt and braces: bind the port directly with httpuv; succeeds only if
      # neither timed-out constructor leaked its server
   server <- httpuv::startServer("0.0.0.0", TEST_PORT, list(call=function(req) list(status=200L)))
   on.exit(try(server$stop(), silent=TRUE), add=TRUE)
   checkEquals(server$getPort(), TEST_PORT)

   TRUE

} # test_openBrowserFalse_timesOut_andFreesPort
#----------------------------------------------------------------------------------------------------
# run when executed as a script (make test: R -f); skipped when RUnit sources this file
# (tests/runTests.R), which discovers and runs test_* functions itself
if (sys.nframe() == 0L)
   runTests()
