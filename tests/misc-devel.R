#### Regression and other checks for 'make check-devel' but *not* for 'make check'

## PR#18555: dummy_fgetc() returning EOF if the connection has an encoding specified

# try to find an available port
port <- NULL
for(p in round(runif(100, 27000, 28000))) {
  sock <- tryCatch(serverSocket(p), error= function(e) NULL)
  if (!is.null(sock)) {
    port <- p
    break
  }
}
stopifnot(!is.null(port))

outgoing <- socketConnection("localhost", port)
incoming <- socketAccept(sock, encoding="UTF-8")
close(sock)
r <- readLines(incoming, 1) # sets EOF_signalled
stopifnot(identical(r, character(0)))
writeLines("hello", outgoing)
close(outgoing)
r <- readLines(incoming, 1) # due to EOF_signalled, readLines() didn't realize
                            # that more data became available
while(isIncomplete(incoming)) {
  socketSelect(list(incoming))
  r <- readLines(incoming, 1)
}
close(incoming)
stopifnot(identical(r, "hello")) # r was character(0) in error


## socketSelect() with a timeout while the help server has input
if(.Platform$OS.type == "unix") {
  sock <- NULL
  for(p in round(runif(100, 27000, 28000))) {
    sock <- tryCatch(serverSocket(p), error= function(e) NULL)
    if (!is.null(sock)) break
  }
  stopifnot(!is.null(sock))
  hport <- suppressMessages(tools::startDynamicHelp())
  stopifnot(hport > 0)
  ## a complete request, then one that the server cannot answer yet
  for(request in c("GET /doc/html/index.html HTTP/1.0\r\n\r\n", "GET /doc")) {
    client <- socketConnection("127.0.0.1", hport, blocking = TRUE)
    cat(request, file = client)
    setTimeLimit(elapsed = 20)
    elapsed <- system.time(r <- socketSelect(list(sock), timeout = 1))[["elapsed"]]
    setTimeLimit()
    close(client)
    stopifnot(!r, elapsed >= 0.9, elapsed < 10)
  }
  close(sock)
  tools::startDynamicHelp(FALSE)
}
## did not return, using all of a CPU, in R <= 4.6.2: the help server was
## never told which of its connections to read

proc.time()
