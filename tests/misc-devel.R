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


## serverSocket(host =) listens on that address only -- PR#19390
sock <- NULL
for(p in round(runif(100, 27000, 28000))) {
  sock <- tryCatch(serverSocket(p, host = "localhost"), error= function(e) NULL)
  if (!is.null(sock)) {
    port <- p
    break
  }
}
msg <- function(expr) tryCatch(expr, error = conditionMessage)
inUse <- function(expr)
  grepl("cannot be opened on host 'localhost'", msg(expr), fixed = TRUE)
## port 0 is any free port, so with it only 'host' can be at fault
stopifnot(!is.null(sock),
          inUse(serverSocket(port, host = "localhost")),
          identical(msg(serverSocket(0, host = NA_character_)),
                    "invalid 'host' argument"),
          identical(msg(serverSocket(0, host = 1)),
                    "invalid 'host' argument"))
## parallel listens on "localhost" for local workers, so it cannot use this
## port.  The timeouts bound the wait for a worker should it listen.
stopifnot(inUse(parallel::makePSOCKcluster(1L, port = port, setup_timeout = 5)),
          inUse(parallel::makePSOCKcluster("localhost", port = port, timeout = 10,
                                           setup_strategy = "sequential")),
          .Platform$OS.type != "unix" ||
          inUse(parallel::makeForkCluster(1L, port = port)))
## Where a second loopback address can be listened on (not on macOS), it
## can be at the port in use at "localhost": 'host' selects the address.
sock2 <- tryCatch(serverSocket(0, host = "127.0.0.2"), error = function(e) NULL)
if (!is.null(sock2)) {
  close(sock2)
  close(serverSocket(port, host = "127.0.0.2"))
}
outgoing <- socketConnection("localhost", port, blocking = TRUE)
incoming <- socketAccept(sock, blocking = TRUE)
close(sock)
## as parallel does for each local worker set up sequentially
close(serverSocket(port, host = "localhost"))
writeLines("hello", outgoing)
stopifnot(identical(readLines(incoming, 1), "hello"))
close(outgoing)
close(incoming)
## serverSocket() listened on all addresses only, in R <= 4.6.z

proc.time()
