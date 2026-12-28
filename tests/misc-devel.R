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


## writeLines() and cat() to a socket connection whose peer is not reading
sock <- NULL
for(p in round(runif(100, 27000, 28000))) {
  sock <- tryCatch(serverSocket(p), error= function(e) NULL)
  if (!is.null(sock)) break
}
stopifnot(!is.null(sock))
outgoing <- socketConnection("localhost", p, blocking = TRUE, timeout = 1)
incoming <- socketAccept(sock)
close(sock)
x <- strrep("x", 2e7)
## repeated, as Windows accepts the first writes whole, whatever their size
w1 <- tryCatch(for(i in 1:10) writeLines(x, outgoing), warning = conditionMessage)
w2 <- tryCatch(cat(x, file = outgoing), warning = conditionMessage)
close(outgoing)
close(incoming)
stopifnot(is.character(w1), is.character(w2))
## both returned silently, with most of the data unsent, in R <= 4.6.2

proc.time()
