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


## serverSocket(host =) listens on that address only
sock <- NULL
for(p in round(runif(100, 27000, 28000))) {
  sock <- tryCatch(serverSocket(p, host = "localhost"), error= function(e) NULL)
  if (!is.null(sock)) {
    port <- p
    break
  }
}
msg <- function(expr) tryCatch(expr, error = conditionMessage)
## port 0: any free port, so these fail because of 'host' only.
## 192.0.2.1 (TEST-NET-1, RFC 5737) is not an address of this machine.
stopifnot(!is.null(sock),
          inherits(tryCatch(serverSocket(port, host = "localhost"),
                            error = identity), "error"),
          grepl("cannot be opened on host '192.0.2.1'",
                msg(serverSocket(0, host = "192.0.2.1")), fixed = TRUE),
          identical(msg(serverSocket(0, host = NA_character_)),
                    "invalid 'host' argument"),
          identical(msg(serverSocket(0, host = 1)),
                    "invalid 'host' argument"))
outgoing <- socketConnection("localhost", port, blocking = TRUE)
incoming <- socketAccept(sock, blocking = TRUE)
close(sock)
writeLines("hello", outgoing)
stopifnot(identical(readLines(incoming, 1), "hello"))
close(outgoing)
close(incoming)
## serverSocket() listened on all addresses only, in R <= 4.6.z

proc.time()
