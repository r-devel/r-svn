/*
 *  R : A Computer Language for Statistical Data
 *  Copyright (C) 2026  The R Core Team
 *
 *  This program is free software; you can redistribute it and/or modify
 *  it under the terms of the GNU General Public License as published by
 *  the Free Software Foundation; either version 2 of the License, or
 *  (at your option) any later version.
 *
 *  This program is distributed in the hope that it will be useful,
 *  but WITHOUT ANY WARRANTY; without even the implied warranty of
 *  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 *  GNU General Public License for more details.
 *
 *  You should have received a copy of the GNU General Public License
 *  along with this program; if not, a copy is available at
 *  https://www.R-project.org/Licenses/
 */

/* The formatted output functions of R.dll, on gnulib's vasnprintf().

   Those defined under their standard names replace the C runtime's for
   everything linked into R.dll.  snprintf() and vsnprintf() cannot be
   replaced that way (mingw-w64's <stdio.h> can define them inline), so
   they are Rwin_snprintf() and Rwin_vsnprintf() here, and <winprintf.h>
   maps the standard names to these. */

#include <config.h>

#include <errno.h>
#include <limits.h>
#include <stdint.h>
#include <stdlib.h>

#include "vasnprintf.h"

int Rwin_snprintf(char *buf, size_t size, const char *format, ...);
int Rwin_vsnprintf(char *buf, size_t size, const char *format, va_list ap);

/* The functions return an int */
static int checked_length(size_t len)
{
    if (len > INT_MAX) {
	errno = EOVERFLOW;
	return -1;
    }
    return (int) len;
}

int Rwin_vsnprintf(char *buf, size_t size, const char *format, va_list ap)
{
    size_t len = size;
    char *out = vasnprintf(size ? buf : NULL, &len, format, ap);

    if (!out)
	return -1;

    /* allocated, as it did not fit with its terminator */
    if (out != buf) {
	if (size) {
	    size_t n = (len < size) ? len : size - 1;

	    memcpy(buf, out, n);
	    buf[n] = '\0';
	}
	free(out);
    }
    return checked_length(len);
}

int Rwin_snprintf(char *buf, size_t size, const char *format, ...)
{
    va_list ap;

    va_start(ap, format);
    int res = Rwin_vsnprintf(buf, size, format, ap);
    va_end(ap);
    return res;
}

int vsprintf(char *buf, const char *format, va_list ap)
{
    /* no more than the address space has after 'buf' */
    size_t size = INT_MAX;

    if (size > ~(uintptr_t) buf)
	size = ~(uintptr_t) buf;
    return Rwin_vsnprintf(buf, size, format, ap);
}

int sprintf(char *buf, const char *format, ...)
{
    va_list ap;

    va_start(ap, format);
    int res = vsprintf(buf, format, ap);
    va_end(ap);
    return res;
}

int vfprintf(FILE *fp, const char *format, va_list ap)
{
    char buf[2000];
    size_t len = sizeof(buf);
    char *out = vasnprintf(buf, &len, format, ap);

    if (!out)
	return -1;

    size_t written = fwrite(out, 1, len, fp);

    if (out != buf)
	free(out);
    if (written < len)
	return -1;
    return checked_length(len);
}

int fprintf(FILE *fp, const char *format, ...)
{
    va_list ap;

    va_start(ap, format);
    int res = vfprintf(fp, format, ap);
    va_end(ap);
    return res;
}

int vprintf(const char *format, va_list ap)
{
    return vfprintf(stdout, format, ap);
}

int printf(const char *format, ...)
{
    va_list ap;

    va_start(ap, format);
    int res = vfprintf(stdout, format, ap);
    va_end(ap);
    return res;
}

int vasprintf(char **ret, const char *format, va_list ap)
{
    size_t len;
    char *out = vasnprintf(NULL, &len, format, ap);

    if (!out)
	return -1;

    if (len > INT_MAX) {
	free(out);
	errno = EOVERFLOW;
	return -1;
    }
    *ret = out;
    return (int) len;
}
