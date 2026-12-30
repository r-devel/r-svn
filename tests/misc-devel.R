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


## Closing a socket connection while a child process is running
if(.Platform$OS.type == "unix") {
  sock <- NULL
  for(p in round(runif(100, 27000, 28000))) {
    sock <- tryCatch(serverSocket(p), error= function(e) NULL)
    if (!is.null(sock)) break
  }
  stopifnot(!is.null(sock))
  for(side in c("server", "client")) {
    outgoing <- socketConnection("localhost", p)
    incoming <- socketAccept(sock)
    ## Keep the child running until we close its input.
    child <- pipe("cat >/dev/null", "w")
    if(side == "server") {
      close(incoming)
      peer <- outgoing
    } else {
      close(outgoing)
      peer <- incoming
    }
    ## the end of file makes the peer readable
    tryCatch(stopifnot(socketSelect(list(peer), timeout = 2),
                       length(readLines(peer, 1L)) == 0L),
             finally = close(child))
    close(peer)
  }
  close(sock)
}
## the child inherited the socket, which kept the connection open until
## the child exited, in R <= 4.6.2

proc.time()
