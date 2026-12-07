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


## inlined calls check the name of their argument as the interpreter does -- PR#18725
ev <- function(code) {
    cond <- function(type) function(cnd)
        list(type, conditionMessage(cnd), conditionCall(cnd))
    tryCatch(list("value", eval(code)),
             error = cond("error"), warning = cond("warning"))
}
checkNames <- function(exprs, type)
    for (e in exprs) {
        val <- ev(e)
        code <- compile(e)
        stopifnot(identical(val[[1]], type), identical(ev(code), val))
    }
## variables, so that the calls are not constant folded
n <- 3; v <- 1.5; s <- "a"
op <- options(warnPartialMatchArgs = FALSE)
## a name that does not match is an error
checkNames(expression(is.null(y = v), is.character(y = v), is.complex(y = v),
                      is.double(y = v), is.integer(y = v), is.logical(y = v),
                      is.name(y = v), is.object(y = v), is.symbol(y = v),
                      exp(y = v), sqrt(y = v), floor(y = v), cos(y = v),
                      seq_along(y = v), seq_len(y = n),
                      switch(y = s, a = 1), switch(a = 1, EXPR = s),
                      local(y = v), local(e = v), local(envir = v)),
           "error")
## a name that matches exactly, or one the function does not check, is not
checkNames(expression(is.null(x = v), is.double(x = v),
                      exp(x = v), sqrt(x = v), floor(x = v), cos(x = v),
                      seq_along(along.with = v), seq_len(length.out = n),
                      switch(EXPR = s, a = 1), local(expr = v),
                      `!`(y = v), `-`(y = v)),
           "value")
## a name that matches partially gives a warning if that is asked for
partialNames <- expression(seq_along(along = v), seq_len(length = n),
                           switch(E = s, a = 1), local(ex = v))
checkNames(partialNames, "value")
options(warnPartialMatchArgs = TRUE)
checkNames(partialNames, "warning")
options(op)
## a name that matches exactly does not prevent inlining
stopifnot(checkCode(quote(is.null(x = v)),
                    c(GETVAR.OP, 1L, ISNULL.OP, RETURN.OP), optimize = 3),
          checkCode(quote(seq_len(length.out = n)),
                    c(GETVAR.OP, 1L, SEQLEN.OP, 0L, RETURN.OP), optimize = 3))
## compiled code accepted any name, and gave no partial matching warning, in R <= 4.6.2

## a local() call that is not inlined can assign in the calling function
f <- function() { try(local(envir = (pi <- 1)), silent = TRUE); pi }
stopifnot(identical(cmpfun(f, options = list(optimize = 3))(), 1))
## the compiled function returned base::pi in R <= 4.6.2
