library(RUnit)
library(BrowserViz)
#----------------------------------------------------------------------------------------------------
# browser-free tests for BrowserViz.  none of these need a web browser:
#
#   - pure logic (json helpers, message handler registration, dispatch, response state)
#   - stub BrowserViz objects for accessors / ready / show / closeWebSocket warning path
#   - http query handling: wsCon$call is a pure function of the request
#   - real httpuv port binding for port selection and constructor error paths
#   - one REAL websocket connection, made without a browser by a short-lived Python
#     child process using the `websockets` library (asyncio).  If python3+websockets
#     is unavailable that single test reports itself skipped; everything else still runs.
#
# ports: this container's httpuv does not resolve ephemeral port 0 (getPort() returns 0),
# so tests sample ports from wide high ranges and retry when a port is in use.  no fixed
# port is required to be free.
#----------------------------------------------------------------------------------------------------
browserVizBrowserFile <- system.file(package="BrowserViz", "browserCode", "dist", "bvDemoApp.html")
PORT_POOL_LO <- 20000L
PORT_POOL_HI <- 39000L
#----------------------------------------------------------------------------------------------------
# internal (non-exported) helpers, reached through the namespace
bvInternal <- function(name) get(name, envir=asNamespace("BrowserViz"))
bvState    <- function()     bvInternal("BrowserViz.state")
bvStatus   <- function()     bvInternal("status")
bvDispatchMap <- function()  bvInternal("dispatchMap")
#----------------------------------------------------------------------------------------------------
# a BrowserViz object with a stub websocketConnection environment: enough for the
# accessor / state methods, no server involved
stubObject <- function(open=FALSE, port=9999L)
{
   wsCon <- new.env(parent=emptyenv())
   wsCon$open <- open
   wsCon$ws <- NULL
   new("BrowserViz", uri=sprintf("http://localhost:%d", port), port=port,
       websocketConnection=wsCon, quiet=TRUE)
}
#----------------------------------------------------------------------------------------------------
# claim an httpuv server on a randomly sampled port; retries on "in use"
claimRandomServer <- function(attempts=100L)
{
   for (i in seq_len(attempts)) {
      p <- sample(PORT_POOL_LO:PORT_POOL_HI, 1L)
      s <- tryCatch(httpuv::startServer("0.0.0.0", p,
                        list(call=function(req) list(status=200L))),
                    error=function(e) NULL)
      if (!is.null(s))
         return(list(server=s, port=p))
      }
   stop("could not claim a random port after ", attempts, " attempts")
}
#----------------------------------------------------------------------------------------------------
# claim two adjacent ports (for port-range tests); retries on "in use"
claimTwoAdjacent <- function(attempts=100L)
{
   for (i in seq_len(attempts)) {
      p <- sample(PORT_POOL_LO:(PORT_POOL_HI-1L), 1L)
      s1 <- tryCatch(httpuv::startServer("0.0.0.0", p,
                       list(call=function(req) list(status=200L))), error=function(e) NULL)
      if (is.null(s1)) next
      s2 <- tryCatch(httpuv::startServer("0.0.0.0", p+1L,
                       list(call=function(req) list(status=200L))), error=function(e) NULL)
      if (!is.null(s2))
         return(list(s1=s1, s2=s2, port=p))
      s1$stop()
      }
   stop("could not claim two adjacent random ports after ", attempts, " attempts")
}
#----------------------------------------------------------------------------------------------------
# rebind a symbol in the BrowserViz imports environment (as test_constructorArgs.R does
# for browseURL); returns a restore function
rebindImport <- function(name, value)
{
   ns <- parent.env(asNamespace("BrowserViz"))
   original <- get(name, envir=ns)
   unlockBinding(name, ns)
   assign(name, value, envir=ns)
   function() {
      assign(name, original, envir=ns)
      lockBinding(name, ns)
      }
}
#----------------------------------------------------------------------------------------------------
runTests <- function()
{
   test_toJSON_fromJSON()
   test_getBrowser()
   test_webBrowserAvailableForTesting()
   test_addRMessageHandler_and_setupMessageHandlers()
   test_dispatchMessage()
   test_handleResponse_and_responseState()
   test_stubObject_accessors()
   test_httpQueryHandler()
   test_portSelection()
   test_constructorArgumentValidation()
   test_constructorTimeoutFreesPort()
   test_realWebsocketRoundTrip()
}
#----------------------------------------------------------------------------------------------------
test_toJSON_fromJSON <- function()
{
   message("--- test_toJSON_fromJSON")

      # scalars must NOT be promoted to arrays: the wrapper's auto_unbox=TRUE default
   checkEquals(as.character(toJSON(5)), "5")
   checkEquals(as.character(toJSON("abc")), "\"abc\"")
   checkEquals(as.character(toJSON(TRUE)), "true")
      # vectors stay arrays
   checkEquals(as.character(toJSON(1:3)), "[1,2,3]")
      # explicit auto_unbox=FALSE restores jsonlite's promotion
   checkEquals(as.character(toJSON(5, auto_unbox=FALSE)), "[5]")

      # round trip of a nested structure through both wrappers
   data <- list(lowercase=letters, uppercase=LETTERS, n=26L, flag=TRUE)
   checkEquals(fromJSON(toJSON(data)), data)

      # data.frame round trip (the documented example)
   df <- data.frame(a=8:10, b=LETTERS[8:10], stringsAsFactors=FALSE)
   checkEquals(fromJSON(toJSON(df)), df)

   TRUE

} # test_toJSON_fromJSON
#----------------------------------------------------------------------------------------------------
test_getBrowser <- function()
{
   message("--- test_getBrowser")
   getBrowser <- bvInternal(".getBrowser")

   old <- options(browser="test-browser-command")
   on.exit(options(old), add=TRUE)
   checkEquals(getBrowser(), "test-browser-command")

   options(browser=NULL)
   checkTrue(is.null(getBrowser()))

   TRUE

} # test_getBrowser
#----------------------------------------------------------------------------------------------------
test_webBrowserAvailableForTesting <- function()
{
   message("--- test_webBrowserAvailableForTesting")

      # under Rscript / R -f we are non-interactive and not on the author's machine,
      # so the heuristic must say FALSE (this is what keeps test_BrowserViz.R skipped)
   checkTrue(!interactive())
   checkEquals(webBrowserAvailableForTesting(), FALSE)

   TRUE

} # test_webBrowserAvailableForTesting
#----------------------------------------------------------------------------------------------------
test_addRMessageHandler_and_setupMessageHandlers <- function()
{
   message("--- test_addRMessageHandler_and_setupMessageHandlers")
   dmap <- bvDispatchMap()

   key <- "testNoBrowserKey"
   checkTrue(!key %in% ls(dmap))
   addRMessageHandler(key, "handleResponse")
   checkTrue(key %in% ls(dmap))
   checkEquals(dmap[[key]], "handleResponse")
      # re-registration overwrites
   addRMessageHandler(key, "someOtherFunction")
   checkEquals(dmap[[key]], "someOtherFunction")
   rm(list=key, envir=dmap)

      # setupMessageHandlers registers the handleResponse callback
   hadKey <- "handleResponse" %in% ls(dmap)
   old <- if (hadKey) dmap[["handleResponse"]] else NULL
   if (hadKey) rm(list="handleResponse", envir=dmap)
   bvInternal("setupMessageHandlers")()
   checkTrue("handleResponse" %in% ls(dmap))
   checkEquals(dmap[["handleResponse"]], "handleResponse")
   if (hadKey) dmap[["handleResponse"]] <- old else rm(list="handleResponse", envir=dmap)

   TRUE

} # test_addRMessageHandler_and_setupMessageHandlers
#----------------------------------------------------------------------------------------------------
test_dispatchMessage <- function()
{
   message("--- test_dispatchMessage")
   dispatchMessage <- bvInternal("dispatchMessage")
   dmap <- bvDispatchMap()
   state <- bvState()
   oldQuiet <- state$quiet
   state$quiet <- TRUE
   on.exit(state$quiet <- oldQuiet, add=TRUE)

      # (a) unknown cmd: no error, no dispatch
   checkTrue(!"testNoBrowserUnknownCmd" %in% ls(dmap))
   result <- dispatchMessage(NULL, list(cmd="testNoBrowserUnknownCmd"), quiet=TRUE)
   checkTrue(is.null(result))

      # (b) known cmd routed to handleResponse: the payload lands in status$result
   st <- bvStatus()
   oldResult <- st$result
   on.exit(st$result <- oldResult, add=TRUE)
   addRMessageHandler("testNoBrowserDispatch", "handleResponse")
   on.exit(rm(list="testNoBrowserDispatch", envir=dmap), add=TRUE)
   msg <- list(cmd="testNoBrowserDispatch", status="success", callback="", payload="dispatched!")
   dispatchMessage(NULL, msg, quiet=TRUE)
   checkEquals(st$result, "dispatched!")

      # (c) registered cmd whose function does not exist: graceful NULL, no error
   dmap[["testNoBrowserMissingFn"]] <- "noSuchFunctionAnywhere"
   on.exit(rm(list="testNoBrowserMissingFn", envir=dmap), add=TRUE)
   result <- tryCatch(dispatchMessage(NULL, list(cmd="testNoBrowserMissingFn"), quiet=TRUE),
                      error=function(e) e)
   checkTrue(!inherits(result, "error"))
   checkTrue(is.null(result))

   TRUE

} # test_dispatchMessage
#----------------------------------------------------------------------------------------------------
test_handleResponse_and_responseState <- function()
{
   message("--- test_handleResponse_and_responseState")
   st <- bvStatus()
   oldResult <- st$result
   on.exit(st$result <- oldResult, add=TRUE)
   obj <- stubObject()

   st$result <- NULL
   checkEquals(browserResponseReady(obj), FALSE)
   checkTrue(is.null(getBrowserResponse(obj)))

      # status "success" stores the payload
   handleResponse(NULL, list(status="success", payload="the answer"))
   checkEquals(browserResponseReady(obj), TRUE)
   checkEquals(getBrowserResponse(obj), "the answer")

      # status "failure" also stores the payload
   handleResponse(NULL, list(status="failure", payload="it broke"))
   checkEquals(browserResponseReady(obj), TRUE)
   checkEquals(getBrowserResponse(obj), "it broke")

      # any other status clears the result
   handleResponse(NULL, list(status="request", payload="ignored"))
   checkEquals(browserResponseReady(obj), FALSE)
   checkTrue(is.null(getBrowserResponse(obj)))

      # list payloads pass through untouched
   payload <- list(a=1:3, b="x")
   handleResponse(NULL, list(status="success", payload=payload))
   checkEquals(getBrowserResponse(obj), payload)

   TRUE

} # test_handleResponse_and_responseState
#----------------------------------------------------------------------------------------------------
test_stubObject_accessors <- function()
{
   message("--- test_stubObject_accessors")

   obj <- stubObject(open=FALSE, port=9999L)
   checkEquals(port(obj), 9999)
   checkEquals(ready(obj), FALSE)

      # show() prints the object summary, including ready state and port
   out <- capture.output(show(obj))
   checkTrue(any(grepl("BrowserViz object", out, fixed=TRUE)))
   checkTrue(any(grepl("ready? FALSE", out, fixed=TRUE)))
   checkTrue(any(grepl("port: 9999", out, fixed=TRUE)))

      # closeWebSocket on a not-open connection warns and returns without error
   w <- tryCatch(closeWebSocket(obj), warning=function(w) w)
   checkTrue(inherits(w, "warning"))
   checkTrue(grepl("not open", conditionMessage(w), fixed=TRUE))

      # open flag drives ready()
   obj@websocketConnection$open <- TRUE
   checkEquals(ready(obj), TRUE)

   TRUE

} # test_stubObject_accessors
#----------------------------------------------------------------------------------------------------
test_httpQueryHandler <- function()
{
   message("--- test_httpQueryHandler")
   setup <- bvInternal(".setupWebSocketHandlers")
   state <- bvState()
   oldQuiet <- state$quiet
   state$quiet <- TRUE
   on.exit(state$quiet <- oldQuiet, add=TRUE)
   oldFn <- state[["httpQueryProcessingFunction"]]
   on.exit(state[["httpQueryProcessingFunction"]] <- oldFn, add=TRUE)

   wsCon <- setup(new.env(parent=emptyenv()), browserVizBrowserFile, quiet=TRUE)
   checkEquals(wsCon$open, FALSE)
   checkTrue(is.null(wsCon$ws))

      # no query string: serve the browser file
   resp <- wsCon$call(list(QUERY_STRING="", HTTP_HOST="localhost:9999"))
   checkEquals(resp$status, 200L)
   checkEquals(resp$body, c(file=browserVizBrowserFile))
   checkEquals(resp$headers[["Content-Type"]], "text/html")

      # query string but no processor registered
   state[["httpQueryProcessingFunction"]] <- NULL
   resp <- wsCon$call(list(QUERY_STRING="x=1"))
   checkEquals(resp$status, 200L)
   checkEquals(resp$body, "no query processor registered")
   checkEquals(resp$headers[["Content-Type"]], "text/html")

      # query string with a registered processor: it receives the raw query string
   seen <- NULL
   state[["httpQueryProcessingFunction"]] <- function(qs) {
      seen <<- qs
      list(body=paste0("processed:", qs), contentType="text/plain")
      }
   resp <- wsCon$call(list(QUERY_STRING="x=1&y=2"))
   checkEquals(seen, "x=1&y=2")
   checkEquals(resp$status, 200L)
   checkEquals(resp$body, "processed:x=1&y=2")
   checkEquals(resp$headers[["Content-Type"]], "text/plain")

   TRUE

} # test_httpQueryHandler
#----------------------------------------------------------------------------------------------------
test_portSelection <- function()
{
   message("--- test_portSelection")
   startServerFn <- bvInternal(".startServerOnFirstAvailableLocalHostPort")
   state <- bvState()
   oldQuiet <- state$quiet
   state$quiet <- TRUE
   on.exit(state$quiet <- oldQuiet, add=TRUE)
   wsCon <- new.env(parent=emptyenv())

      # (a) all ports free: the first port of the range is chosen
   cl <- claimRandomServer()
   on.exit(try(cl$server$stop(), silent=TRUE), add=TRUE)
   cl$server$stop()   # release it so the function under test can bind it
   result <- startServerFn(cl$port:(cl$port+2L), wsCon)
   on.exit(try(result$server$stop(), silent=TRUE), add=TRUE)
   checkEquals(result$port, cl$port)
   checkTrue("WebServer" %in% class(result$server))
   result$server$stop()

      # (b) first port busy: the function skips to the next free port
   cl <- claimTwoAdjacent()
   on.exit(try(cl$s1$stop(), silent=TRUE), add=TRUE)
   on.exit(try(cl$s2$stop(), silent=TRUE), add=TRUE)
   cl$s2$stop()   # keep p busy, free p+1
   result <- startServerFn(cl$port:(cl$port+1L), wsCon)
   on.exit(try(result$server$stop(), silent=TRUE), add=TRUE)
   checkEquals(result$port, cl$port+1L)
   result$server$stop()

      # (c) every port busy: NULL port, so the constructor can report it
   cl <- claimTwoAdjacent()
   on.exit(try(cl$s1$stop(), silent=TRUE), add=TRUE)
   on.exit(try(cl$s2$stop(), silent=TRUE), add=TRUE)
   result <- startServerFn(cl$port:(cl$port+1L), wsCon)
   checkTrue(is.null(result$port))
   checkTrue(is.null(result$server))
   err <- tryCatch(BrowserViz(portRange=cl$port:(cl$port+1L), browserFile=browserVizBrowserFile,
                              quiet=TRUE, openBrowser=FALSE, connectionTimeout=1),
                   error=function(e) e)
   checkTrue(inherits(err, "error"))
   checkTrue(grepl("no available ports", conditionMessage(err), fixed=TRUE))

   TRUE

} # test_portSelection
#----------------------------------------------------------------------------------------------------
test_constructorArgumentValidation <- function()
{
   message("--- test_constructorArgumentValidation")
   checkTrue(file.exists(browserVizBrowserFile))

   failsWith <- function(expected, ...) {
      err <- tryCatch(BrowserViz(browserFile=browserVizBrowserFile, quiet=TRUE, ...),
                      error=function(e) e)
      checkTrue(inherits(err, "error"))
         # the error must come from the argument validation itself, not from some
         # later failure (e.g. a connection timeout)
      checkTrue(grepl(expected, conditionMessage(err), fixed=TRUE))
      }

      # openBrowser must be a single non-NA logical.  connectionTimeout=1 keeps any
      # (hypothetical) unvalidated call from hanging
   failsWith("is.logical(openBrowser)", openBrowser="yes", connectionTimeout=1)
   failsWith("!is.na(openBrowser)", openBrowser=NA, connectionTimeout=1)
   failsWith("length(openBrowser) == 1", openBrowser=c(TRUE, FALSE), connectionTimeout=1)
      # connectionTimeout must be a single positive non-NA number.  openBrowser=FALSE
      # keeps any (hypothetical) unvalidated call from launching a browser
   failsWith("connectionTimeout > 0", connectionTimeout=0, openBrowser=FALSE)
   failsWith("connectionTimeout > 0", connectionTimeout=-1, openBrowser=FALSE)
   failsWith("!is.na(connectionTimeout)", connectionTimeout=NA_real_, openBrowser=FALSE)
   failsWith("is.numeric(connectionTimeout)", connectionTimeout="10", openBrowser=FALSE)
   failsWith("length(connectionTimeout) == 1", connectionTimeout=c(1, 2), openBrowser=FALSE)
      # browserFile must exist
   err <- tryCatch(BrowserViz(browserFile="/no/such/file.html", quiet=TRUE,
                              openBrowser=FALSE, connectionTimeout=1),
                   error=function(e) e)
   checkTrue(inherits(err, "error"))
   checkTrue(grepl("file.exists(browserFile)", conditionMessage(err), fixed=TRUE))

   TRUE

} # test_constructorArgumentValidation
#----------------------------------------------------------------------------------------------------
test_constructorTimeoutFreesPort <- function()
{
   message("--- test_constructorTimeoutFreesPort")

      # stub browseURL so no browser can ever be launched, even if openBrowser=TRUE
   calls <- 0L
   restore <- rebindImport("browseURL", function(...) { calls <<- calls + 1L; invisible(NULL) })
   on.exit(restore(), add=TRUE)

      # sample a free port; retry if someone else grabbed it between claim and use
   for (attempt in 1:10) {
      cl <- claimRandomServer()
      p <- cl$port
      cl$server$stop()

      capture <- textConnection("stderrLines", open="w", local=TRUE)
      sink(capture, type="message")
      t0 <- Sys.time()
      err <- tryCatch(BrowserViz(portRange=p, browserFile=browserVizBrowserFile, quiet=TRUE,
                                 openBrowser=FALSE, connectionTimeout=1),
                      error=function(e) e)
      elapsed <- as.numeric(difftime(Sys.time(), t0, units="secs"))
      sink(type="message")
      close(capture)
      captured <- paste(stderrLines, collapse="\n")

      url <- sprintf("http://localhost:%d", p)
      if (inherits(err, "error") && grepl(url, conditionMessage(err), fixed=TRUE))
         break   # our port was used as intended
      }
   checkTrue(inherits(err, "error"))
   checkEquals(calls, 0L)                                    # browseURL never called
   checkTrue(grepl(url, captured, fixed=TRUE))               # URL reported via message()
   checkTrue(grepl(url, conditionMessage(err), fixed=TRUE))  # error mentions the URL
   checkTrue(grepl("connectionTimeout", conditionMessage(err), fixed=TRUE))
   checkTrue(elapsed < 30)                                   # timed out, did not hang

      # the timed-out constructor must have freed the port: we can bind it again
   server <- httpuv::startServer("0.0.0.0", p, list(call=function(req) list(status=200L)))
   on.exit(try(server$stop(), silent=TRUE), add=TRUE)
   checkEquals(server$getPort(), p)

   TRUE

} # test_constructorTimeoutFreesPort
#----------------------------------------------------------------------------------------------------
# a real websocket connection, no browser: python3 + the `websockets` library plays the
# browser side.  the script connects, then echoes the payloads of roundTripTest and the
# title for getWindowTitle/setWindowTitle, using the same reply protocol as bvdemo.js:
#   {cmd: msg.callback, status: "success", callback: "", payload: ...}
#----------------------------------------------------------------------------------------------------
pythonWsClientAvailable <- function()
{
   if (.Platform$OS.type == "windows")   # the client is started through a POSIX shell pipe
      return(FALSE)
   python <- Sys.which("python3")
   if (!nzchar(python))
      return(FALSE)
      # connect(proxy=None) needs websockets >= 14; older versions raise TypeError
   probe <- paste("import inspect, websockets;",
                  "exit(0 if 'proxy' in inspect.signature(websockets.connect).parameters else 1)")
   status <- system2(python, c("-c", shQuote(probe)), stdout=FALSE, stderr=FALSE)
   identical(status, 0L)
}
#----------------------------------------------------------------------------------------------------
test_realWebsocketRoundTrip <- function()
{
   message("--- test_realWebsocketRoundTrip")

   if (!pythonWsClientAvailable()) {
      message("    SKIPPED: python3 with the 'websockets' library is not available")
      return(TRUE)
      }

   clientScript <- tempfile(fileext=".py")
   on.exit(unlink(clientScript), add=TRUE)
   writeLines(c(
      "import asyncio, json, sys, websockets",
      "async def main():",
      "    url = sys.argv[1]",
      "    # proxy=None: never route localhost through an HTTP(S)_PROXY from the environment",
      "    async with websockets.connect(url, proxy=None) as ws:",
      "        print('CONNECTED', flush=True)",
      "        title = 'initial python title'",
      "        async for raw in ws:",
      "            msg = json.loads(raw)",
      "            cmd = msg.get('cmd')",
      "            if cmd == 'roundTripTest':",
      "                payload = msg['payload']",
      "            elif cmd == 'getWindowTitle':",
      "                payload = title",
      "            elif cmd == 'setWindowTitle':",
      "                title = msg['payload']['title']",
      "                payload = title",
      "            else:",
      "                payload = ''",
      "            reply = {'cmd': msg.get('callback', ''), 'status': 'success',",
      "                     'callback': '', 'payload': payload}",
      "            await ws.send(json.dumps(reply))",
      "asyncio.run(main())"),
      clientScript)

   restore <- rebindImport("browseURL", function(...) invisible(NULL))
   on.exit(restore(), add=TRUE)

   obj <- NULL
   for (attempt in 1:3) {
      cl <- claimRandomServer()
      p <- cl$port
      cl$server$stop()
      con <- pipe(sprintf("%s -u %s ws://localhost:%d 2>/dev/null",
                          shQuote(Sys.which("python3")), shQuote(clientScript), p), open="r")
      obj <- tryCatch(BrowserViz(portRange=p, browserFile=browserVizBrowserFile, quiet=TRUE,
                                 openBrowser=FALSE, connectionTimeout=10),
                      error=function(e) e)
      if (!inherits(obj, "error") && port(obj) == p)
         break
      close(con)
      obj <- NULL
      }
   checkTrue(!is.null(obj))
   on.exit({
      try(suppressWarnings(closeWebSocket(obj)), silent=TRUE)
      try(close(con), silent=TRUE)
      }, add=TRUE)

   checkTrue(ready(obj))
   checkEquals(port(obj), p)

      # the python client announced its connection
   line <- readLines(con, n=1)
   checkEquals(line, "CONNECTED")

      # real round trip through the websocket: JSON in, JSON out, unchanged
   data <- list(lowercase=letters, uppercase=LETTERS)
   json.returned <- roundTripTest(obj, data)
   checkEquals(fromJSON(json.returned), data)

      # window title get/set over the same connection
   checkEquals(getBrowserWindowTitle(obj), "initial python title")
   setBrowserWindowTitle(obj, "title set from R")
   checkEquals(getBrowserWindowTitle(obj), "title set from R")

      # closeWebSocket shuts the server down; ready() goes FALSE
   closeWebSocket(obj)
   checkEquals(ready(obj), FALSE)

   TRUE

} # test_realWebsocketRoundTrip
#----------------------------------------------------------------------------------------------------
# run when executed as a script (make test: R -f); skipped when RUnit sources this file
# (tests/runTests.R), which discovers and runs test_* functions itself
if (sys.nframe() == 0L)
   runTests()
