/*
 *  R : A Computer Language for Statistical Data Analysis
 *  Copyright (C) 2015-2026 R Core Team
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

/* R.dll formats with gnulib's vasnprintf() (src/extra/vasnprintf), not
   with the C runtime: its output does not depend on the version of the
   runtime, and it has what the UCRT lacks or mingw-w64 lacks (arguments
   with positions as translated messages use them, 80-bit long doubles,
   C99 rounding and "inf"/"nan").

   The other printf functions are replaced when R.dll is linked, but
   mingw-w64's <stdio.h> can define snprintf and vsnprintf inline, hence
   this header. */

#ifndef R_WINPRINTF_H
#define R_WINPRINTF_H

#include <stddef.h>
#include <stdarg.h>

int Rwin_snprintf(char *buf, size_t size, const char *format, ...);
int Rwin_vsnprintf(char *buf, size_t size, const char *format, va_list ap);
#define snprintf Rwin_snprintf
#define vsnprintf Rwin_vsnprintf

#endif  /* not R_WINPRINTF_H */
