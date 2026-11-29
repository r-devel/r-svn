library(compiler)

options(keep.source=TRUE)

## very minimal
x <- 2
stopifnot(eval(compile(quote(x + 1))) == 3)

## simple code generation
checkCode <- function(expr, code, optimize = 2) {
    v <- compile(expr, options = list(optimize = optimize))
    d <- .Internal(disassemble(v))[[2]][-1]
    dd <- as.integer(eval(substitute(code), getNamespace("compiler")))
    identical(d, dd)
}
x <- 2
stopifnot(checkCode(quote(x + 1),
                    c(GETVAR.OP, 1L,
                      LDCONST.OP, 2L,
                      ADD.OP, 0L,
                      RETURN.OP)))
f <- function(x) x
checkCode(quote({f(1); f(2)}),
          c(GETFUN.OP, 1L,
            PUSHCONSTARG.OP, 3L,
            CALL.OP, 4L,
            POP.OP,
            GETFUN.OP, 1L,
            PUSHCONSTARG.OP, 6L,
            CALL.OP, 7L,
            RETURN.OP))


## names and ... args
f <- function(...) list(...)
stopifnot(identical(f(1, 2), cmpfun(f)(1, 2)))

f <- function(...) list(x = ...)
stopifnot(identical(f(1, 2), cmpfun(f)(1, 2)))


## substitute and argument constant folding
f <- function(x) substitute(x)
g <- function() f(1 + 2)
v1 <- g()
f <- cmpfun(f)
g <- cmpfun(g)
v2 <- g()
stopifnot(identical(v1, v2))


## simple loops
sr <- function(x) {
    n <- length(x)
    i <- 1
    s <- 0
    repeat {
        if (i > n) break
        s <- s + x[i]
        i <- i + 1
    }
    s
}
sw <- function(x) {
    n <- length(x)
    i <- 1
    s <- 0
    while (i <= n) {
        s <- s + x[i]
        i <- i + 1
    }
    s
}
sf <- function(x) {
    s <- 0
    for (y in x)
        s <- s + y
    s
}
src <- cmpfun(sr)
swc <- cmpfun(sw)
sfc <- cmpfun(sf)
x <- 1 : 5
stopifnot(src(x) == sr(x))
stopifnot(swc(x) == sw(x))
stopifnot(sfc(x) == sf(x))


## Check that the handlers have been associated with the correct package
h <- ls(compiler:::inlineHandlers, all.names = TRUE)
p <- sub("package:", "", sapply(h, find))
pp <- sapply(h, function(n) get(n, compiler:::inlineHandlers)$package)
stopifnot(identical(p, pp))


## Check assumption about simple .Internals
## These are .External calls now.
## stopifnot(all(sapply(compiler:::safeStatsInternals,
##                      function(f)
##                      compiler:::is.simpleInternal(get(f, "package:stats")))))

stopifnot(all(sapply(compiler:::safeBaseInternals,
                     function(f)
                     compiler:::is.simpleInternal(get(f, "package:base")))))


## identical() with the default options is compiled to IDENTICAL.OP
stopifnot(compiler:::is.simpleInternal(identical))
stopifnot(checkCode(quote(identical(x, y)),
                    c(GETVAR.OP, 1L,
                      INCLNK.OP,
                      GETVAR.OP, 2L,
                      DECLNK.OP,
                      IDENTICAL.OP,
                      RETURN.OP),
                    optimize = 3))
stopifnot(checkCode(quote(identical(y = y, x = x, num.eq = TRUE)),
                    c(GETVAR.OP, 1L,
                      INCLNK.OP,
                      GETVAR.OP, 2L,
                      DECLNK.OP,
                      IDENTICAL.OP,
                      RETURN.OP),
                    optimize = 3))
stopifnot(checkCode(quote(identical(x, NULL)),
                    c(GETVAR.OP, 1L,
                      LDNULL.OP,
                      IDENTICAL.OP,
                      RETURN.OP),
                    optimize = 3))

## x is evaluated before y, whatever the order in the call
idorder <- cmpfun(function() { v <- 0L; identical(y = v, x = (v <- 1L)) })
stopifnot(idorder())

## the first value is protected while the second one is computed
idprot <- cmpfun(function() {
    x <- vector("double", 2L)
    identical(x, x + { x <- NULL; 1 })
})
stopifnot(! idprot())
idprot <- cmpfun(function() {
    x <- vector("double", 2L)
    delayedAssign("y", x + { x <- NULL; 1 })
    identical(x, y)
})
stopifnot(! idprot())
usesIdenticalOp <- function(expr) {
    v <- compile(expr, options = list(optimize = 3))
    compiler:::IDENTICAL.OP %in% .Internal(disassemble(v))[[2]][-1]
}
stopifnot(! usesIdenticalOp(quote(identical(x, y, num.eq = FALSE))),
          ! usesIdenticalOp(quote(identical(x, y, extptr.as.ref = TRUE))),
          ! usesIdenticalOp(quote(identical(x, y, ignore.srcref = z))))
## other option values are still compiled as the .Internal call
idcode <- function(expr) {
    v <- compile(expr, options = list(optimize = 3))
    .Internal(disassemble(v))[[2]][-1]
}
stopifnot(identical(idcode(quote(identical(x, y, num.eq = FALSE))),
                    idcode(quote(.Internal(identical(x, y, FALSE, TRUE, TRUE,
                                                     TRUE, FALSE, TRUE,
                                                     FALSE))))))

## the instruction agrees with the .Internal call
idop <- cmpfun(function(x, y) identical(x, y))
idref <- function(x, y)
    .Internal(identical(x, y, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, FALSE))
e1 <- new.env()
e2 <- structure(new.env(), class = "foo")
vals <- list(NULL, quote(expr = ), quote(a), quote(b), quote(a + b),
             TRUE, FALSE, NA, 1L, 2L, NA_integer_, 1:1, 1:3, c(1L, 2L, 3L),
             1, 2, 0, -0, NA_real_, NaN, c(1, 2, 3), 1i, "a", "b",
             NA_character_, character(), list(), list(1L), list(1),
             structure(1L, class = "foo"), structure(1L, names = "a"),
             factor("a"), asS4(1L), globalenv(), emptyenv(), e1, e2,
             sum, c, idref, function(x) x, pairlist(a = 1), raw(1),
             expression(a))
for (i in seq_along(vals))
    for (j in seq_along(vals))
        stopifnot(identical(idop(vals[[i]], vals[[j]]),
                            idref(vals[[i]], vals[[j]])))
stopifnot(idop(NULL, NULL), ! idop(NULL, list()),
          idop(quote(expr = ), quote(expr = )), ! idop(quote(expr = ), quote(a)),
          idop(1:3, c(1L, 2L, 3L)), ! idop(1L, 1), ! idop(1L, asS4(1L)),
          idop(e1, e1), ! idop(e1, e2), idop(0, -0), ! idop(NA_real_, NaN))

## closures that differ only in their environments are not identical
mkclo <- function() function(x) x
clo1 <- mkclo()
clo2 <- mkclo()
stopifnot(! idop(clo1, clo2), ! idref(clo1, clo2),
          identical(clo1, clo2, ignore.environment = TRUE))

## operands the interpreter keeps unboxed on its stack
idimm <- cmpfun(function(i, d, n) {
    c(identical(i + 1L, 2L), identical(i, 1L), identical(1L, i),
      identical(i + 1L, 3L), identical(i + 1L, 2), identical(d + 1, 2),
      identical(d + 1, 2L), identical(d + NA_real_, NA_real_),
      identical(d + NaN, NA_real_), identical(d - 1, -0),
      identical(i > 0L, TRUE), identical(i > 0L, FALSE),
      identical(i > 0L, NA), identical(i > 0L, 1L),
      identical(1:n, 1L), identical(1:n, i + 0L), identical(1:n, 1:2),
      identical(n:1, i), identical(i == 1L, d == 1))
})
stopifnot(identical(idimm(1L, 1, 1L),
                    c(TRUE, TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, TRUE,
                      FALSE, TRUE, TRUE, FALSE, FALSE, FALSE, TRUE, TRUE,
                      FALSE, TRUE, TRUE)))

## visibility, and use as a condition
idvis <- cmpfun(function(x) identical(x, invisible(x)))
stopifnot(withVisible(idvis(1))$visible)
idif <- cmpfun(function(x) if (identical(x, quote(expr = ))) "missing" else "not")
stopifnot(idif(quote(expr = )) == "missing", idif(quote(a)) == "not",
          idif(NULL) == "not")


## quote() of a symbol is compiled to a constant load
stopifnot(checkCode(quote(quote(x)),
                    c(LDCONST.OP, 1L,
                      RETURN.OP),
                    optimize = 3),
          checkCode(quote(quote(x + y)),
                    c(CALLSPECIAL.OP, 0L,
                      RETURN.OP),
                    optimize = 3),
          checkCode(quote(quote(expr = )),
                    c(LDCONST.OP, 1L,
                      RETURN.OP),
                    optimize = 3),
          checkCode(quote(quote(NULL)),
                    c(CALLSPECIAL.OP, 0L,
                      RETURN.OP),
                    optimize = 3),
          checkCode(quote(quote(1L)),
                    c(CALLSPECIAL.OP, 0L,
                      RETURN.OP),
                    optimize = 3),
          checkCode(quote(quote(e = x)),
                    c(CALLSPECIAL.OP, 0L,
                      RETURN.OP),
                    optimize = 3),
          checkCode(quote(quote(...)),
                    c(CALLSPECIAL.OP, 0L,
                      RETURN.OP),
                    optimize = 3))
qf <- cmpfun(function(...)
    list(quote(a), quote(a + b), quote(expr = b), quote(1L), quote(2),
         quote(TRUE), quote(NULL), quote("s"), quote(e = a), quote(...)))
stopifnot(identical(qf(),
                    list(as.name("a"), call("+", as.name("a"), as.name("b")),
                         as.name("b"), 1L, 2, TRUE, NULL, "s", as.name("a"),
                         as.name("..."))))
qmiss <- cmpfun(function() quote(expr = ))
stopifnot(identical(qmiss(), formals(function(x) NULL)$x))
qerr <- cmpfun(function(which)
    switch(which, quote(), quote(a, b), quote(foo = a)))
for (i in 1:3)
    stopifnot(inherits(tryCatch(qerr(i), error = identity), "error"))

## the quoted call is not modified through the value of quote()
qmod <- cmpfun(function() {
    x <- quote(f(a))
    x[[1]] <- quote(g)
    list(x, quote(f(a)))
})
stopifnot(identical(qmod(), list(quote(g(a)), quote(f(a)))))
stopifnot(withVisible(cmpfun(function(x) { invisible(x); quote(a) })(1))$visible)
