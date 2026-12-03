### Windows-only regression tests

## closing a graphics window could segfault in Windows
windows(record = TRUE)
plot(1)
dev.off()
gc()
## segfaulted in 2.0.0


## Using a closed progress bar (PR#13709)
bar = winProgressBar(min = 0, max = 100, width = 300)
setWinProgressBar(bar, 25)
close(bar)
try(setWinProgressBar(bar, 50))
## segfaulted in 2.9.0


## trio peculiarity with %a, and incorrect fix
x <- sprintf("%a", 1:8)
y <- c("0x1p+0", "0x1p+1", "0x1.8p+1", "0x1p+2", "0x1.4p+2", "0x1.8p+2",
       "0x1.cp+2", "0x1p+3")
stopifnot(identical(x, y))


## binary mode in download.file(,method="wininet") (PR#17715)
src <- file.path(tempdir(), "source.bin")
dst <- file.path(tempdir(), "target.bin")
url <- file.path("file://", src)
d <- as.raw(0x1a)
writeBin(d, src)
download.file(url, dst, method = "wininet", mode = "wb")
dstbin <- readBin(dst, "raw")
stopifnot(identical(d, dstbin))


## file.copy(copy.date = TRUE) opened the files for exclusive access when
## copying the file time, so the time was not copied if the source file was
## open elsewhere and concurrent attempts to open the source file could fail (PR#19187)
src <- tempfile("source")
dir <- tempfile("target")
writeLines("hello", src)
dir.create(dir)
Sys.setFileTime(src, as.POSIXct("2020-01-01 12:00:00", tz = "UTC"))
con <- file(src, "rb")
## copy into an existing directory, so that the internal copy code is used
ok <- file.copy(src, dir, copy.date = TRUE)
close(con)
dst <- file.path(dir, basename(src))
stopifnot(ok, file.mtime(src) == print(file.mtime(dst)))
## the file time was not copied in R <= 4.6.1


## numbers are formatted by gnulib's vasnprintf(), no longer by trio
stopifnot(exprs = {
    identical(sprintf("%.0f", 2^70), "1180591620717411303424")
    identical(format(2^70, scientific = FALSE), "1180591620717411303424")
    ## a tie at 16 digits: format.c must round as printutils.c does
    identical(format(1e15 + 0.5, digits = 16, scientific = TRUE), "1e+15")
    identical(sprintf("%.0f", c(0.5, 1.5, 2.5)), c("0", "2", "2"))
    identical(sprintf("%.3f", 18266.3125), "18266.312")
    identical(sprintf("%.15g", -128710289995254.5), "-128710289995254")
    ## 1e-5 and 1e-300 as hex, which parses exactly without long double
    identical(sprintf("%.30e", 0x1.4f8b588e368f1p-17),
              "1.000000000000000081803053914031e-05")
    identical(sprintf("%.17e", 0x1.56e1fc2f8f359p-997),
              "1.00000000000000003e-300")
    identical(sprintf("%5.1f|%-5.0f|%+.2e", 2.25, 3, 12345.678),
              "  2.2|3    |+1.23e+04")
    identical(sprintf(c("%05d", "%+d", "% d", "%#x"), 255L),
              c("00255", "+255", " 255", "0xff"))
    ## the space flag with o, x and X, inside the width, as with trio
    identical(sprintf(c("% x", "% o", "% X", "% 5x|", "% 05x", "%- 5x|"), 255L),
              c(" ff", " 377", " FF", "   ff|", " 00ff", " ff  |"))
    identical(sprintf("% 012x", -1L), " 000ffffffff")
    identical(sprintf(c("%a", "%A", "%.3a", "%10a|"), c(0.1, 255.5, 1/3, 1)),
              c("0x1.999999999999ap-4", "0X1.FFP+7", "0x1.555p-2", "    0x1p+0|"))
    ## a tie under a precision is rounded up, as with trio
    identical(sprintf(c("%.1a", "%.1a", "%.2a", "%.0a"),
                      c(1.03125, -1.15625, 0x1.128p+0, 1.5)),
              c("0x1.1p+0", "-0x1.3p+0", "0x1.13p+0", "0x2p+0"))
    ## subnormal numbers have the leading digit 1 too, as with trio
    identical(sprintf(c("%a", "%a", "%.3a", "%A"),
                      c(2^-1074, 3 * 2^-1030, 3 * 2^-1074, 2^-1023 - 2^-1074)),
              c("0x1p-1074", "0x1.8p-1029", "0x1.800p-1073",
                "0X1.FFFFFFFFFFFFCP-1024"))
    identical(unserialize(serialize(2^-1074, NULL, ascii = TRUE)), 2^-1074)
    ## strings are padded with spaces, also for the 0 flag
    identical(sprintf("%05s|%-5s|", "a", "b"), "    a|b    |")
    ## "%p" and null strings in C-level formats
    grepl("^<environment: 0x[0-9a-f]{16}>$", format(new.env()))
    identical(format(new("externalptr")), "<pointer: (nil)>")
    identical(capture.output(print(new("externalptr"))), "<pointer: (nil)>")
    grepl("^@0x[0-9a-f]{16} ", capture.output(.Internal(inspect(1L))))
    grepl("^@0x[0-9a-f]{16} .* <\\(nil\\)>$",
          capture.output(.Internal(inspect(new("externalptr")))))
    ## the ' flag where the locale does not group digits
    identical(formatC(1e10, format = "fg", flag = "'", width = 14),
              "   10000000000")
    identical(formatC(1234.5, format = "f", flag = "'"), "1234.5000")
    identical(formatC(42L, width = 8, flag = "0+'"), "+0000042")
    identical(formatC(42L, width = 8, flag = "0 '"), " 0000042")
})
## trio gave wrong digits beyond about 20 significant ones, and "" for the
## last, in R <= 4.6.x


## numbers are printed with "." whatever LC_NUMERIC is (see ?locales)
old <- Sys.getlocale("LC_NUMERIC")
if (nzchar(suppressWarnings(Sys.setlocale("LC_NUMERIC", "German_Germany.1252")))) {
    x <- c(sprintf("%.1f", 1.5), format(2.5), deparse(0.25))
    Sys.setlocale("LC_NUMERIC", old)
    stopifnot(identical(x, c("1.5", "2.5", "0.25")))
}


## hexadecimal ASCII serialization round trip, written with %a, read with %lg
x <- c(0.1, 1/3, -2.5, 2^-1074, 3 * 2^-1074, .Machine$double.xmax, pi * 1e300)
stopifnot(identical(unserialize(serialize(x, NULL, ascii = NA)), x))
## read by trio's sscanf in R <= 4.6.x


## positional arguments in translated C-level messages, in a child process
## as these tests run in the C locale, which has no translations
if (capabilities("NLS") && !is.na(.popath)) {
    lc <- Sys.getenv(c("LC_ALL", "LC_CTYPE"), unset = NA)
    Sys.unsetenv(names(lc))
    out <- system2(file.path(R.home("bin"), "Rscript"),
                   c("--vanilla", "-e",
                     shQuote("Sys.setLanguage('ja'); sprintf('%s', 1, 2, 3)")),
                   stdout = TRUE, stderr = TRUE)
    if (any(!is.na(lc)))
        do.call(Sys.setenv, as.list(lc[!is.na(lc)]))
    stopifnot(is.null(attr(out, "status")))
    ## unless the Japanese catalog could not be used
    if (!any(grepl("arguments not used", out, fixed = TRUE)))
        stopifnot(any(grepl("'%s'[^0-9$]*2[^0-9]", out, useBytes = TRUE)),
                  !any(grepl("$", out, fixed = TRUE)))
}
## the UCRT's printf() has no positional arguments


## %ls arguments the locale cannot represent are shown as <U+xxxx> -- PR#17958
old <- Sys.getlocale("LC_CTYPE")
Sys.setlocale("LC_CTYPE", "C")
w <- tryCatch(file(file.path(tempdir(), "\u20ac\u0101.txt"), "r"),
              warning = conditionMessage)
Sys.setlocale("LC_CTYPE", old)
stopifnot(grepl("<U+20AC><U+0101>.txt", w, fixed = TRUE))
