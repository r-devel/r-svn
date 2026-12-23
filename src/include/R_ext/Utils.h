/*
 *  R : A Computer Language for Statistical Data Analysis
 *  Copyright (C) 1998-2026    The R Core Team
 *
 *  This header file is free software; you can redistribute it and/or modify
 *  it under the terms of the GNU Lesser General Public License as published by
 *  the Free Software Foundation; either version 2.1 of the License, or
 *  (at your option) any later version.

 *  This file is part of R. R is distributed under the terms of the
 *  GNU General Public License, either Version 2, June 1991 or Version 3,
 *  June 2007. See doc/COPYRIGHTS for details of the copyright status of R.
 *
 *  This program is distributed in the hope that it will be useful,
 *  but WITHOUT ANY WARRANTY; without even the implied warranty of
 *  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 *  GNU Lesser General Public License for more details.
 *
 *  You should have received a copy of the GNU Lesser General Public License
 *  along with this program; if not, a copy is available at
 *  https://www.R-project.org/Licenses/
 *
 *
 * Generally useful  UTILITIES  *NOT* relying on R internals (from Defn.h)
 */

/* Included by R.h: some are API (documented in R-exts), 
   others are noted below. */

#ifndef R_EXT_UTILS_H_
#define R_EXT_UTILS_H_

#include <R_ext/Boolean.h>
#include <R_ext/Complex.h>
#include <R_ext/Visibility.h>

#if defined(__cplusplus) && !defined(DO_NOT_USE_CXX_HEADERS)
# include <cstddef>
# define R_SIZE_T std::size_t
#else
# include <stddef.h>
# define R_SIZE_T size_t
#endif

#define revsort       Rf_revsort
#define iPsort        Rf_iPsort
#define rPsort        Rf_rPsort
#define cPsort        Rf_cPsort
#define IndexWidth    Rf_IndexWidth
//#define setIVector    Rf_setIVector
//#define setRVector    Rf_setRVector
#define StringFalse   Rf_StringFalse
#define StringTrue    Rf_StringTrue
#define isBlankString Rf_isBlankString

#ifdef  __cplusplus
extern "C" {
#endif

/* ../../main/sort.c : */
R_DLL_EXPORT void	R_isort(int*, int);
R_DLL_EXPORT void	R_rsort(double*, int);
R_DLL_EXPORT void	R_csort(Rcomplex*, int);
R_DLL_EXPORT void    rsort_with_index(double *, int *, int); // not remapped.
R_DLL_EXPORT void	revsort(double*, int*, int);/* reverse; sort i[] alongside */
R_DLL_EXPORT void	iPsort(int*,    int, int);
R_DLL_EXPORT void	rPsort(double*, int, int);
R_DLL_EXPORT void	cPsort(Rcomplex*, int, int);

/* ../../main/qsort.c : */
/* dummy renamed to II to avoid problems with g++ on Solaris */
R_DLL_EXPORT void R_qsort    (double *v,         R_SIZE_T i, R_SIZE_T j);
R_DLL_EXPORT void R_qsort_I  (double *v, int *II, int i, int j);
R_DLL_EXPORT void R_qsort_int  (int *iv,         R_SIZE_T i, R_SIZE_T j);
R_DLL_EXPORT void R_qsort_int_I(int *iv, int *II, int i, int j);
#ifdef R_RS_H
R_DLL_EXPORT void F77_NAME(qsort4)(double *v, int *indx, int *ii, int *jj);
R_DLL_EXPORT void F77_NAME(qsort3)(double *v,            int *ii, int *jj);
#endif

// listed as callable from C in WRE
#ifdef R_RS_H
R_DLL_EXPORT int F77_SUB(i1mach)(int *i);
R_DLL_EXPORT double F77_SUB(d1mach)(int *i);
#endif
    
/* ../../main/util.c  and others : */
R_DLL_EXPORT const char *R_ExpandFileName(const char *);
#ifdef Win32
// not API
R_DLL_EXPORT const char *R_ExpandFileNameUTF8(const char *);
#endif
/*  attribute_hidden and no longer used.
void	setIVector(int*, int, int);
void	setRVector(double*, int, double);
*/
/* Experimental API */
R_DLL_EXPORT Rboolean StringFalse(const char *); // used by iotools
R_DLL_EXPORT Rboolean StringTrue(const char *); // used by iotools
R_DLL_EXPORT Rboolean isBlankString(const char *); // used by iotools and openxlsx2

/* These two are guaranteed to use '.' as the decimal point,
   and to accept "NA". Documented since 4.4.0 patched.
 */
R_DLL_EXPORT double R_atof(const char *str);
R_DLL_EXPORT double R_strtod(const char *c, char **end);

R_DLL_EXPORT char *R_tmpnam(const char *prefix, const char *tempdir);
R_DLL_EXPORT char *R_tmpnam2(const char *prefix, const char *tempdir, const char *fileext);
R_DLL_EXPORT void R_free_tmpnam(char *name);

R_DLL_EXPORT void R_CheckUserInterrupt(void);
R_DLL_EXPORT void R_CheckStack(void);
R_DLL_EXPORT void R_CheckStack2(R_SIZE_T);


/* ../../appl/interv.c: first and also in Applic.h 
   Both are API
*/
R_DLL_EXPORT int findInterval(double *xt, int n, double x,
		 Rboolean rightmost_closed,  Rboolean all_inside, int ilo,
		 int *mflag);
R_DLL_EXPORT int findInterval2(double *xt, int n, double x,
		  Rboolean rightmost_closed,  Rboolean all_inside, Rboolean left_open,
		  int ilo, int *mflag);
/* Removed in 4.5.0, but still API according to WRE */
#ifdef R_RS_H
// Was Rboolean*, but that is not possible in Fortran.
R_DLL_EXPORT int F77_SUB(interv)(double *xt, int *n, double *x,
		    int *rightmost_closed, int *all_inside,
		    int *ilo, int *mflag);
#endif
 
/* not API, no longer in R
void find_interv_vec(double *xt, int *n,	double *x,   int *nx,
		     int *rightmost_closed, int *all_inside, int *indx);
*/

/* ../../appl/maxcol.c */
R_DLL_EXPORT void R_max_col(double *matrix, int *nr, int *nc, int *maxes, int *ties_meth);

#ifdef  __cplusplus
}
#endif

#endif /* R_EXT_UTILS_H_ */
