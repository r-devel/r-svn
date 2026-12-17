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

/* What gnulib's configure script would find out, written by hand for the
   one configuration R builds this directory in: mingw-w64 with the UCRT.
   The gnulib sources include this file as <config.h>, so this directory
   must come first in the include path (and R's own config.h is not seen).

   See R_changes for the hooks named R_VASNPRINTF_*. */

#ifndef R_VASNPRINTF_CONFIG_H
#define R_VASNPRINTF_CONFIG_H

#define _GL_CONFIG_H_INCLUDED 1

/* So that <stdio.h> declares the UCRT's functions, not mingw-w64's own
   formatter: only integers and characters are passed on to them. */
#define __USE_MINGW_ANSI_STDIO 0

#include <stddef.h>
#include <stdarg.h>
#include <stdio.h>
#include <string.h>
#include <wchar.h>
#include <float.h>
#include <limits.h>
#include <stdint.h>
#include <assert.h> /* static_assert */

/* The C23 width macros, which the gnulib sources test with #if: gnulib
   would replace <limits.h> and <stdint.h> to have them. */
#ifndef INT_WIDTH
# define INT_WIDTH __INT_WIDTH__
#endif
#ifndef LONG_WIDTH
# define LONG_WIDTH __LONG_WIDTH__
#endif
#ifndef INT8_WIDTH
# define INT8_WIDTH 8
# define UINT8_WIDTH 8
# define INT16_WIDTH 16
# define UINT16_WIDTH 16
# define INT32_WIDTH 32
# define UINT32_WIDTH 32
# define INT64_WIDTH 64
# define UINT64_WIDTH 64
# define INT_FAST8_WIDTH __INT_FAST8_WIDTH__
# define UINT_FAST8_WIDTH __INT_FAST8_WIDTH__
# define INT_FAST16_WIDTH __INT_FAST16_WIDTH__
# define UINT_FAST16_WIDTH __INT_FAST16_WIDTH__
# define INT_FAST32_WIDTH __INT_FAST32_WIDTH__
# define UINT_FAST32_WIDTH __INT_FAST32_WIDTH__
# define INT_FAST64_WIDTH __INT_FAST64_WIDTH__
# define UINT_FAST64_WIDTH __INT_FAST64_WIDTH__
#endif

/* Compiler support, from gnulib's m4/gnulib-common.m4 */
#define _GL_GNUC_PREREQ(major, minor) \
    ((major) < __GNUC__ + ((minor) <= __GNUC_MINOR__))
#define _GL_INLINE static inline
#define _GL_INLINE_HEADER_BEGIN
#define _GL_INLINE_HEADER_END
#define _GL_ATTRIBUTE_PURE __attribute__ ((__pure__))
#define _GL_ATTRIBUTE_FALLTHROUGH __attribute__ ((__fallthrough__))
#define _GL_ATTRIBUTE_FORMAT(spec) __attribute__ ((__format__ spec))
#define _GL_ATTRIBUTE_SPEC_PRINTF_STANDARD __printf__

/* The C library */
#define HAVE_STDINT_H 1
#define HAVE_WINT_T 1
#define HAVE_WCRTOMB 1
#define HAVE_MBRTOWC 1
#define HAVE_WCSLEN 1
#define HAVE_WCSNLEN 1
#define HAVE_DECL_WCSNLEN 1
#define HAVE_STRNLEN 1
#define HAVE_ALLOCA 1
#define HAVE_SNPRINTF 1
#define HAVE_SNPRINTF_RETVAL_C99 1
#define HAVE_SNPRINTF_TRUNCATION_C99 1
#define HAVE_ISNAND_IN_LIBC 1
#define HAVE_ISNANL_IN_LIBC 1
#define HAVE_FREXP_IN_LIBC 1
#define HAVE_LDEXP_IN_LIBC 1
#if LDBL_MANT_DIG == DBL_MANT_DIG /* as on aarch64 */
# define HAVE_SAME_LONG_DOUBLE_AS_DOUBLE 1
#endif
#define mbszero(ps) memset ((ps), 0, sizeof (mbstate_t))

/* What vasnprintf.c formats itself.  With all of these, the output does
   not depend on the version of the C runtime: only integers, pointers and
   narrow characters are passed on to it, one directive at a time. */
#define NEED_PRINTF_DOUBLE 1
#define NEED_PRINTF_LONG_DOUBLE 1
#define NEED_PRINTF_INFINITE_DOUBLE 1
#define NEED_PRINTF_INFINITE_LONG_DOUBLE 1
#define NEED_PRINTF_DIRECTIVE_A 1
#define NEED_PRINTF_DIRECTIVE_F 1
#define NEED_PRINTF_DIRECTIVE_LS 1
#define NEED_PRINTF_DIRECTIVE_LC 1
#define NEED_PRINTF_FLAG_GROUPING 1
#define NEED_PRINTF_FLAG_GROUPING_INT 1
#define NEED_PRINTF_FLAG_ZERO 1
#define NEED_PRINTF_WITH_N_DIRECTIVE 1
#define ENABLE_WCHAR_FALLBACK 1


/* The hooks for R's changes (see R_changes) */

#if defined _WIN32 && defined _UCRT

/* R.dll defines sprintf() itself (compat.c) on top of vasnprintf(), so
   vasnprintf.c cannot use that name for the C runtime's. */
static inline int R_ucrt_sprintf(char *buf, const char *format, ...)
{
    va_list ap;

    va_start(ap, format);
    int res = __stdio_common_vsprintf(0, buf, (size_t) -1, format, NULL, ap);
    va_end(ap);
    return res < 0 ? -1 : res;
}

static inline int R_ucrt_snprintf(char *buf, size_t size, const char *format,
				  ...)
{
    va_list ap;

    va_start(ap, format);
    int res = __stdio_common_vsprintf(_CRT_INTERNAL_PRINTF_STANDARD_SNPRINTF_BEHAVIOR,
				      buf,
				      size,
				      format,
				      NULL,
				      ap);
    va_end(ap);
    return res < 0 ? -1 : res;
}

# define R_VASNPRINTF_SPRINTF R_ucrt_sprintf
# define R_VASNPRINTF_SNPRINTF R_ucrt_snprintf

#endif /* _WIN32 && _UCRT */

/* "%I64d", "%I32d" and "%Id" (for a size_t or ptrdiff_t, which have 64
   bits on Windows), as trio and the UCRT take them. */
#define R_VASNPRINTF_MS_SIZES 1

/* R for Windows has always printed numbers with ".", whatever LC_NUMERIC
   is (see ?locales). */
#define R_VASNPRINTF_DECIMAL_POINT '.'

/* Exponents have at least two digits, as C99 says and as the UCRT prints
   them; gnulib takes the three of the older runtime on Windows. */
#define R_VASNPRINTF_C99_EXPONENT 1

/* "%a" writes a subnormal number as it writes the others, "0x1p-1074", as
   trio did: gnulib would keep the smallest exponent of a normal number and
   write "0x0.0000000000001p-1022", where a precision cuts the digits and
   keeps the zeros ("%.3a" gave "0x0.000p-1022"). */
#define R_VASNPRINTF_HEX_NORMALIZED 1

/* A tie of "%a" under a precision is rounded up, as trio rounded it:
   "%.1a" of 0x1.28p+0 is "0x1.3p+0", where gnulib would give "0x1.2p+0". */
#define R_VASNPRINTF_HEX_TIES_UP 1

/* The space flag puts a space before the number for o, u, x and X as well,
   as with trio and as ?sprintf describes the flag: C defines it for signed
   conversions only, and the UCRT would ignore it. */
#define R_VASNPRINTF_SPACE_UNSIGNED 1

/* The 0 flag pads numbers only, as with trio: C leaves it undefined for
   strings and characters, which the UCRT would pad with zeros.  The ' flag
   groups the digits of a decimal number and is dropped elsewhere: the
   UCRT, which does not know it, would print it. */
#define R_VASNPRINTF_FLAGS(flags, conversion)				\
    ((flags)								\
     & ~(((conversion) == 's' || (conversion) == 'c') ? FLAG_ZERO : 0)	\
     & ~(strchr("diufFgG", (conversion)) ? 0 : FLAG_GROUP))

/* A wide character which the current locale cannot represent is shown as
   <U+xxxx>, as R does elsewhere: PR#17958 */
static inline size_t R_wctomb_fallback(char *s, wchar_t wc)
{
    static const char hex[] = "0123456789ABCDEF";
    unsigned long u = (unsigned long) wc;
    int digits = (u > 0xFFFF) ? 8 : 4;
    char *p = s;

    *p++ = '<';
    *p++ = 'U';
    *p++ = '+';
    for (int shift = 4 * (digits - 1); shift >= 0; shift -= 4)
	*p++ = hex[(u >> shift) & 0xF];
    *p++ = '>';
    return (size_t) (p - s);
}

#define R_VASNPRINTF_WCTOMB_FALLBACK R_wctomb_fallback

/* "%p" as R for Windows has always printed it: "0x" and all the digits of
   the address in lower case, or "(nil)", whatever the flags and width. */
static inline size_t R_format_pointer(char *s, const void *p)
{
    static const char hex[] = "0123456789abcdef";
    size_t u = (size_t) p;
    char *q = s;

    if (!p) {
	memcpy(s, "(nil)", 5);
	return 5;
    }

    *q++ = '0';
    *q++ = 'x';
    for (int shift = 8 * (int) sizeof(void *) - 4; shift >= 0; shift -= 4)
	*q++ = hex[(u >> shift) & 0xF];
    return (size_t) (q - s);
}

#define R_VASNPRINTF_POINTER_MAX (2 + 2 * sizeof(void *))
#define R_VASNPRINTF_POINTER R_format_pointer

#endif /* not R_VASNPRINTF_CONFIG_H */
