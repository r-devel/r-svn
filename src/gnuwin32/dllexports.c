/*
 *  R : A Computer Language for Statistical Data Analysis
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

/* Entry points of R.dll which cannot be marked with R_DLL_EXPORT where
   they are declared: those defined in Fortran, in bundled code which is
   not compiled as part of R proper, or in objects which are also linked
   into the front-ends.

   Each line adds an '-export' directive for the linker to this object. */

#include <R_ext/RS.h> /* for F77_SUB */

/* aligned(1) and the missing terminator keep the section free of padding */
#define EXPORT_SYMBOL_(sym)						\
    static const char export_##sym[sizeof(" -export:" #sym) - 1]	\
	__attribute__((section(".drectve"), aligned(1), used)) =	\
	" -export:" #sym
#define EXPORT_SYMBOL(sym) EXPORT_SYMBOL_(sym)
#define EXPORT_F77(name) EXPORT_SYMBOL(F77_SUB(name))

/* LINPACK, src/appl: declared in R_ext/Linpack.h and R_ext/Applic.h */
EXPORT_F77(dpbfa);
EXPORT_F77(dpbsl);
EXPORT_F77(dpoco);
EXPORT_F77(dpodi);
EXPORT_F77(dpofa);
EXPORT_F77(dposl);
EXPORT_F77(dqrcf);
EXPORT_F77(dqrdc);
EXPORT_F77(dqrdc2);
EXPORT_F77(dqrls);
EXPORT_F77(dqrqty);
EXPORT_F77(dqrqy);
EXPORT_F77(dqrrsd);
EXPORT_F77(dqrsl);
EXPORT_F77(dqrxb);
EXPORT_F77(dsvdc);
EXPORT_F77(dtrco);
EXPORT_F77(dtrsl);

/* printing and error signalling for Fortran code, src/main/xxxpr.f */
EXPORT_F77(dblepr);
EXPORT_F77(dblepr1);
EXPORT_F77(intpr);
EXPORT_F77(intpr1);
EXPORT_F77(labelpr);
EXPORT_F77(realpr);
EXPORT_F77(realpr1);
EXPORT_F77(rexit);
EXPORT_F77(rwarn);

/* src/extra/intl: what the macros in libintl.h call */
EXPORT_SYMBOL(libintl_dcgettext);
EXPORT_SYMBOL(libintl_dgettext);
EXPORT_SYMBOL(libintl_dngettext);
EXPORT_SYMBOL(libintl_gettext);

/* src/extra/trio/compat.c: replacements for the C runtime's functions */
EXPORT_SYMBOL(fprintf);
EXPORT_SYMBOL(printf);
EXPORT_SYMBOL(sprintf);
EXPORT_SYMBOL(vasprintf);
EXPORT_SYMBOL(vfprintf);
EXPORT_SYMBOL(vprintf);
EXPORT_SYMBOL(vsprintf);

/* rhome.c and shext.c: rhome.o and shext.o are linked into Rcmd.exe and
   the like too, which should not export anything */
EXPORT_SYMBOL(R_putenv_path_cpy);
EXPORT_SYMBOL(freeRHOME);
EXPORT_SYMBOL(freeRHOMElong);
EXPORT_SYMBOL(freeRUser);
EXPORT_SYMBOL(free_R_HOME);
EXPORT_SYMBOL(getRHOME);
EXPORT_SYMBOL(getRHOMElong);
EXPORT_SYMBOL(getRUser);
EXPORT_SYMBOL(get_R_HOME);
