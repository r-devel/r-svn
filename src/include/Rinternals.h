/*
 *  R : A Computer Language for Statistical Data Analysis
 *  Copyright (C) 1999--2026  The R Core Team.
 *  Copyright (C) 1995, 1996  Robert Gentleman and Ross Ihaka
 *
 *  This header file is free software; you can redistribute it and/or modify
 *  it under the terms of the GNU Lesser General Public License as published by
 *  the Free Software Foundation; either version 2.1 of the License, or
 *  (at your option) any later version.
 *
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
 */

/* This file is installed and available to packages. Some entry points
   and variables are experimental and subject to change on short
   notice.  See chapter 6 of 'Writing R Extensions'.
 */

#ifndef R_INTERNALS_H_
#define R_INTERNALS_H_

#ifdef __cplusplus
# include <cstdio>
# include <climits>
# include <cstddef>
#else
# include <stdio.h>
# include <limits.h> /* for INT_MAX */
# include <stddef.h> /* for ptrdiff_t, which is required by C99 */
#endif

#include <R_ext/Arith.h>
#include <R_ext/Boolean.h>
#include <R_ext/Complex.h>
#include <R_ext/Error.h>  // includes NORET macro
#include <R_ext/Memory.h>
#include <R_ext/Utils.h>
#include <R_ext/Print.h>
#include <R_ext/Rdynload.h> // for DL_FUNC
#include <R_ext/Visibility.h>

#include <R_ext/libextern.h>

/* both config.h and Rconfig.h set SIZEOF_SIZE_T, but Rconfig.h is
   skipped if config.h has already been included. */
#ifndef R_CONFIG_H
# include <Rconfig.h>
#endif

#ifdef __cplusplus
extern "C" {
#endif

typedef unsigned char Rbyte;

/* type for length of (standard, not long) vectors etc */
typedef int R_len_t;
#define R_LEN_T_MAX INT_MAX

#if ( SIZEOF_SIZE_T > 4 )
# define LONG_VECTOR_SUPPORT
#endif

#ifdef LONG_VECTOR_SUPPORT
    typedef ptrdiff_t R_xlen_t;
# define R_XLEN_T_MAX 4503599627370496
# define R_SHORT_LEN_MAX 2147483647
# define R_PRIdXLEN_T "td"
#else
    typedef int R_xlen_t;
# define R_XLEN_T_MAX R_LEN_T_MAX
# define R_PRIdXLEN_T "d"
#endif

#ifndef TESTING_WRITE_BARRIER
# define INLINE_PROTECT
#endif

/* Fundamental Data Types:  These are largely Lisp
 * influenced structures, with the exception of LGLSXP,
 * INTSXP, REALSXP, CPLXSXP and STRSXP which are the
 * element types for S-like data objects.
 *
 *			--> TypeTable[] in ../main/util.c for  typeof()
 */

/*  These exact numeric values are seldom used, but they are, e.g., in
 *  ../main/subassign.c, and they are serialized.
*/
#ifndef enum_SEXPTYPE
/* NOT YET using enum:
 *  1)	The internal SEXPREC struct has 'SEXPTYPE type : 5'
 *	(making FUNSXP and CLOSXP equivalent in there),
 *	giving (-Wall only ?) warnings all over the place
 * 2)	Many switch(type) { case ... } statements need a final `default:'
 *	added in order to avoid warnings like [e.g. l.170 of ../main/util.c]
 *	  "enumeration value `FUNSXP' not handled in switch"
 */
typedef unsigned int SEXPTYPE;

#define NILSXP	     0	  /* nil = NULL */
#define SYMSXP	     1	  /* symbols */
#define LISTSXP	     2	  /* lists of dotted pairs */
#define CLOSXP	     3	  /* closures */
#define ENVSXP	     4	  /* environments */
#define PROMSXP	     5	  /* promises: [un]evaluated closure arguments */
#define LANGSXP	     6	  /* language constructs (special lists) */
#define SPECIALSXP   7	  /* special forms */
#define BUILTINSXP   8	  /* builtin non-special forms */
#define CHARSXP	     9	  /* "scalar" string type (internal only)*/
#define LGLSXP	    10	  /* logical vectors */
/* 11 and 12 were factors and ordered factors in the 1990s */
#define INTSXP	    13	  /* integer vectors */
#define REALSXP	    14	  /* real variables */
#define CPLXSXP	    15	  /* complex variables */
#define STRSXP	    16	  /* string vectors */
#define DOTSXP	    17	  /* dot-dot-dot object */
#define ANYSXP	    18	  /* make "any" args work.
			     Used in specifying types for symbol
			     registration to mean anything is okay  */
#define VECSXP	    19	  /* generic vectors */
#define EXPRSXP	    20	  /* expressions vectors */
#define BCODESXP    21    /* byte code */
#define EXTPTRSXP   22    /* external pointer */
#define WEAKREFSXP  23    /* weak reference */
#define RAWSXP      24    /* raw bytes */
#define OBJSXP      25    /* object, non-vector  */
#define S4SXP       25    /* same as OBJSXP, retained for back compatability */

/* used for detecting PROTECT issues in memory.c */
#define NEWSXP      30    /* fresh node created in new page */
#define FREESXP     31    /* node released by GC */

#define FUNSXP      99    /* Closure or Builtin or Special */


#else /* NOT YET */
/*------ enum_SEXPTYPE ----- */
typedef enum {
    NILSXP	= 0,	/* nil = NULL */
    SYMSXP	= 1,	/* symbols */
    LISTSXP	= 2,	/* lists of dotted pairs */
    CLOSXP	= 3,	/* closures */
    ENVSXP	= 4,	/* environments */
    PROMSXP	= 5,	/* promises: [un]evaluated closure arguments */
    LANGSXP	= 6,	/* language constructs (special lists) */
    SPECIALSXP	= 7,	/* special forms */
    BUILTINSXP	= 8,	/* builtin non-special forms */
    CHARSXP	= 9,	/* "scalar" string type (internal only)*/
    LGLSXP	= 10,	/* logical vectors */
    INTSXP	= 13,	/* integer vectors */
    REALSXP	= 14,	/* real variables */
    CPLXSXP	= 15,	/* complex variables */
    STRSXP	= 16,	/* string vectors */
    DOTSXP	= 17,	/* dot-dot-dot object */
    ANYSXP	= 18,	/* make "any" args work */
    VECSXP	= 19,	/* generic vectors */
    EXPRSXP	= 20,	/* expressions vectors */
    BCODESXP	= 21,	/* byte code */
    EXTPTRSXP	= 22,	/* external pointer */
    WEAKREFSXP	= 23,	/* weak reference */
    RAWSXP	= 24,	/* raw bytes */
    OBJSXP	= 25,	/* S4 non-vector */

    NEWSXP      = 30,   /* fresh node created in new page */
    FREESXP     = 31,   /* node released by GC */

    FUNSXP	= 99	/* Closure or Builtin */
} SEXPTYPE;
#endif

/* These are also used with the write barrier on, in attrib.c and util.c */
#define TYPE_BITS 5
#define MAX_NUM_SEXPTYPE (1<<TYPE_BITS)

typedef struct SEXPREC *SEXP;


/* Define SWITCH_TO_NAMED to use the 'NAMED' mechanism instead of
   reference counting. */
#if ! defined(SWITCH_TO_NAMED) && ! defined(SWITCH_TO_REFCNT)
# define SWITCH_TO_REFCNT
#endif

#if defined(SWITCH_TO_REFCNT) && ! defined(COMPUTE_REFCNT_VALUES)
# define COMPUTE_REFCNT_VALUES
#endif
#if defined(SWITCH_TO_REFCNT) && ! defined(ADJUST_ENVIR_REFCNTS)
# define ADJUST_ENVIR_REFCNTS
#endif


#define CHAR(x) R_CHAR(x)
R_DLL_EXPORT const char *(R_CHAR)(SEXP x);

/* Various tests with macro versions in the internal headers such as Defn.h */
R_DLL_EXPORT Rboolean (Rf_isNull)(SEXP s);
R_DLL_EXPORT Rboolean (Rf_isSymbol)(SEXP s);
R_DLL_EXPORT Rboolean (Rf_isLogical)(SEXP s);
R_DLL_EXPORT Rboolean (Rf_isReal)(SEXP s);
R_DLL_EXPORT Rboolean (Rf_isComplex)(SEXP s);
R_DLL_EXPORT Rboolean (Rf_isExpression)(SEXP s);
R_DLL_EXPORT Rboolean (Rf_isEnvironment)(SEXP s);
R_DLL_EXPORT Rboolean (Rf_isString)(SEXP s);
R_DLL_EXPORT Rboolean (Rf_isObject)(SEXP s);

#define IS_SIMPLE_SCALAR(x, type) \
    (IS_SCALAR(x, type) && ATTRIB(x) == R_NilValue)

#define NAMEDMAX 7
#ifdef SWITCH_TO_REFCNT
# define INCREMENT_NAMED(x) do { } while (0)
# define DECREMENT_NAMED(x) do { } while (0)
#else
# define INCREMENT_NAMED(x) do {			\
	SEXP __x__ = (x);				\
	if (NAMED(__x__) != NAMEDMAX)			\
	    SET_NAMED(__x__, NAMED(__x__) + 1);		\
    } while (0)
# define DECREMENT_NAMED(x) do {			    \
	SEXP __x__ = (x);				    \
	int __n__ = NAMED(__x__);			    \
	if (__n__ > 0 && __n__ < NAMEDMAX)		    \
	    SET_NAMED(__x__, __n__ - 1);		    \
    } while (0)
#endif

/* Macros for some common idioms. */
#ifdef USE_RINTERNALS
# ifdef SWITCH_TO_REFCNT
#  define MAYBE_SHARED(x) (REFCNT(x) > 1)
#  define NO_REFERENCES(x) (REFCNT(x) == 0)
# else
#  define MAYBE_SHARED(x) (NAMED(x) > 1)
#  define NO_REFERENCES(x) (NAMED(x) == 0)
# endif
#else
R_DLL_EXPORT int (MAYBE_SHARED)(SEXP x);
R_DLL_EXPORT int (NO_REFERENCES)(SEXP x);
#endif
#define MAYBE_REFERENCED(x) (! NO_REFERENCES(x))
#define NOT_SHARED(x) (! MAYBE_SHARED(x))

/* Accessor functions.  Many are declared using () to avoid the macro
   definitions in the internal headers.
   The function STRING_ELT is used as an argument to arrayAssign even
   if the macro version is in use.
*/

/* General Cons Cell Attributes */
R_DLL_EXPORT int  (TYPEOF)(SEXP x);
R_DLL_EXPORT void DUPLICATE_ATTRIB(SEXP to, SEXP from);
R_DLL_EXPORT void SHALLOW_DUPLICATE_ATTRIB(SEXP to, SEXP from);
R_DLL_EXPORT void (MARK_NOT_MUTABLE)(SEXP x);
R_DLL_EXPORT void CLEAR_ATTRIB(SEXP x);
R_DLL_EXPORT int  (ANY_ATTRIB)(SEXP x);
#define NO_ATTRIB(x) (! ANY_ATTRIB(x))

/* Vector Access Functions */
R_DLL_EXPORT int  (LENGTH)(SEXP x);
R_DLL_EXPORT R_xlen_t (XLENGTH)(SEXP x);
R_DLL_EXPORT int  (IS_LONG_VEC)(SEXP x);

R_DLL_EXPORT int  *(LOGICAL)(SEXP x);
R_DLL_EXPORT int  *(INTEGER)(SEXP x);
R_DLL_EXPORT Rbyte *(RAW)(SEXP x);
R_DLL_EXPORT double *(REAL)(SEXP x);
R_DLL_EXPORT Rcomplex *(COMPLEX)(SEXP x);
R_DLL_EXPORT const int  *(LOGICAL_RO)(SEXP x);
R_DLL_EXPORT const int  *(INTEGER_RO)(SEXP x);
R_DLL_EXPORT const Rbyte *(RAW_RO)(SEXP x);
R_DLL_EXPORT const double *(REAL_RO)(SEXP x);
R_DLL_EXPORT const Rcomplex *(COMPLEX_RO)(SEXP x);
//SEXP (STRING_ELT)(SEXP x, R_xlen_t i);
R_DLL_EXPORT SEXP (VECTOR_ELT)(SEXP x, R_xlen_t i);
R_DLL_EXPORT void SET_STRING_ELT(SEXP x, R_xlen_t i, SEXP v);
R_DLL_EXPORT SEXP SET_VECTOR_ELT(SEXP x, R_xlen_t i, SEXP v);
R_DLL_EXPORT const SEXP *(STRING_PTR_RO)(SEXP x);
R_DLL_EXPORT const SEXP *(VECTOR_PTR_RO)(SEXP x);

R_DLL_EXPORT R_xlen_t INTEGER_GET_REGION(SEXP sx, R_xlen_t i, R_xlen_t n, int *buf);
R_DLL_EXPORT R_xlen_t REAL_GET_REGION(SEXP sx, R_xlen_t i, R_xlen_t n, double *buf);
R_DLL_EXPORT R_xlen_t LOGICAL_GET_REGION(SEXP sx, R_xlen_t i, R_xlen_t n, int *buf);
R_DLL_EXPORT R_xlen_t COMPLEX_GET_REGION(SEXP sx, R_xlen_t i, R_xlen_t n, Rcomplex *buf);
R_DLL_EXPORT R_xlen_t RAW_GET_REGION(SEXP sx, R_xlen_t i, R_xlen_t n, Rbyte *buf);

/* metadata access */
R_DLL_EXPORT int INTEGER_IS_SORTED(SEXP x);
R_DLL_EXPORT int INTEGER_NO_NA(SEXP x);
R_DLL_EXPORT int REAL_IS_SORTED(SEXP x);
R_DLL_EXPORT int REAL_NO_NA(SEXP x);
//int LOGICAL_IS_SORTED(SEXP x);
R_DLL_EXPORT int LOGICAL_NO_NA(SEXP x);
R_DLL_EXPORT int STRING_IS_SORTED(SEXP x);
R_DLL_EXPORT int STRING_NO_NA(SEXP x);

/* List Access Functions */
/* These also work for ... objects */
#define CONS(a, b)	Rf_cons((a), (b))		/* data lists */
#define LCONS(a, b)	Rf_lcons((a), (b))		/* language lists */

R_DLL_EXPORT SEXP (TAG)(SEXP e);
R_DLL_EXPORT SEXP (CDR)(SEXP e);
R_DLL_EXPORT SEXP (CAAR)(SEXP e);
R_DLL_EXPORT SEXP (CDAR)(SEXP e);
R_DLL_EXPORT SEXP (CADR)(SEXP e);
R_DLL_EXPORT SEXP (CDDR)(SEXP e);
R_DLL_EXPORT SEXP (CDDDR)(SEXP e);
R_DLL_EXPORT SEXP (CADDR)(SEXP e);
R_DLL_EXPORT SEXP (CADDDR)(SEXP e);
R_DLL_EXPORT SEXP (CAD4R)(SEXP e);
R_DLL_EXPORT SEXP (CAD5R)(SEXP e);
//int  (MISSING)(SEXP x);
R_DLL_EXPORT void SET_TAG(SEXP x, SEXP y);
R_DLL_EXPORT SEXP SETCAR(SEXP x, SEXP y);
R_DLL_EXPORT SEXP SETCDR(SEXP x, SEXP y);
R_DLL_EXPORT SEXP SETCADR(SEXP x, SEXP y);
R_DLL_EXPORT SEXP SETCADDR(SEXP x, SEXP y);
R_DLL_EXPORT SEXP SETCADDDR(SEXP x, SEXP y);
R_DLL_EXPORT SEXP SETCAD4R(SEXP e, SEXP y);

/* Closure Access Functions */
//SEXP (FORMALS)(SEXP x);
//SEXP (BODY)(SEXP x);
//SEXP (CLOENV)(SEXP x);
//int  (RDEBUG)(SEXP x);
//int  (RSTEP)(SEXP x);
//int  (RTRACE)(SEXP x);
//void (SET_RDEBUG)(SEXP x, int v);
//void (SET_RSTEP)(SEXP x, int v);
//void (SET_RTRACE)(SEXP x, int v);
R_DLL_EXPORT SEXP R_mkClosure(SEXP, SEXP, SEXP);
R_DLL_EXPORT SEXP R_ClosureFormals(SEXP);
R_DLL_EXPORT SEXP R_ClosureBody(SEXP);
R_DLL_EXPORT SEXP R_ClosureEnv(SEXP);

/* Symbol Access Functions */
R_DLL_EXPORT SEXP (PRINTNAME)(SEXP x);
//SEXP (SYMVALUE)(SEXP x);
//SEXP (INTERNAL)(SEXP x);
//int  (DDVAL)(SEXP x);

/* Environment Access Functions */
R_DLL_EXPORT SEXP R_ParentEnv(SEXP);

/* Pointer Protection and Unprotection */
#define PROTECT(s)	Rf_protect(s)
#define UNPROTECT(n)	Rf_unprotect(n)
#define UNPROTECT_PTR(s)	Rf_unprotect_ptr(s)

/* We sometimes need to coerce a protected value and place the new
   coerced value under protection.  For these cases PROTECT_WITH_INDEX
   saves an index of the protection location that can be used to
   replace the protected value using REPROTECT. */
typedef int PROTECT_INDEX;
#define PROTECT_WITH_INDEX(x,i) R_ProtectWithIndex(x,i)
#define REPROTECT(x,i) R_Reprotect(x,i)

/* Evaluation Environment */
LibExtern SEXP	R_GlobalEnv;	    /* The "global" environment */

LibExtern SEXP  R_EmptyEnv;	    /* An empty environment at the root of the
				    	environment tree */
LibExtern SEXP  R_BaseEnv;	    /* The base environment; formerly R_NilValue */
LibExtern SEXP	R_BaseNamespace;    /* The (fake) namespace for base */

LibExtern SEXP	R_Srcref;           /* Current srcref, for debuggers */

/* Special Values */
LibExtern SEXP	R_NilValue;	    /* The nil object */
LibExtern SEXP	R_UnboundValue;	    /* Unbound marker */
LibExtern SEXP	R_MissingArg;	    /* Missing argument marker */
#ifdef __MAIN__
attribute_hidden
#else
extern
#endif
SEXP	R_RestartToken;     /* Marker for restarted function calls */

/* Symbol Table Shortcuts */
LibExtern SEXP	R_AsCharacterSymbol;/* "as.character" */
LibExtern SEXP	R_AtsignSymbol;	    /* "@" */
LibExtern SEXP	R_baseSymbol; // <-- backcompatible version of:
LibExtern SEXP	R_BaseSymbol;	// "base"
LibExtern SEXP	R_BraceSymbol;	    /* "{" */
LibExtern SEXP	R_Bracket2Symbol;   /* "[[" */
LibExtern SEXP	R_BracketSymbol;    /* "[" */
LibExtern SEXP	R_ClassSymbol;	    /* "class" */
LibExtern SEXP	R_DeviceSymbol;	    /* ".Device" */
LibExtern SEXP	R_DimNamesSymbol;   /* "dimnames" */
LibExtern SEXP	R_DimSymbol;	    /* "dim" */
LibExtern SEXP	R_DollarSymbol;	    /* "$" */
LibExtern SEXP	R_DotsSymbol;	    /* "..." */
LibExtern SEXP	R_DoubleColonSymbol;// "::"
LibExtern SEXP	R_DropSymbol;	    /* "drop" */
LibExtern SEXP	R_EvalSymbol;	    /* "eval" */
LibExtern SEXP	R_FunctionSymbol;   /* "function" */
LibExtern SEXP	R_LastvalueSymbol;  /* ".Last.value" */
LibExtern SEXP	R_LevelsSymbol;	    /* "levels" */
LibExtern SEXP	R_ModeSymbol;	    /* "mode" */
LibExtern SEXP	R_NaRmSymbol;	    /* "na.rm" */
LibExtern SEXP	R_NameSymbol;	    /* "name" */
LibExtern SEXP	R_NamesSymbol;	    /* "names" */
LibExtern SEXP	R_NamespaceEnvSymbol;// ".__NAMESPACE__."
LibExtern SEXP	R_PackageSymbol;    /* "package" */
LibExtern SEXP	R_PreviousSymbol;   /* "previous" */
LibExtern SEXP	R_QuoteSymbol;	    /* "quote" */
LibExtern SEXP	R_RowNamesSymbol;   /* "row.names" */
LibExtern SEXP	R_SeedsSymbol;	    /* ".Random.seed" */
LibExtern SEXP	R_SortListSymbol;   /* "sort.list" */
LibExtern SEXP	R_SourceSymbol;	    /* "source" */
LibExtern SEXP	R_SpecSymbol;	// "spec"
LibExtern SEXP	R_TripleColonSymbol;// ":::"
LibExtern SEXP	R_TspSymbol;	    /* "tsp" */

LibExtern SEXP  R_dot_defined;      /* ".defined" */
LibExtern SEXP  R_dot_Method;       /* ".Method" */
LibExtern SEXP	R_dot_packageName;// ".packageName"
LibExtern SEXP  R_dot_target;       /* ".target" */
LibExtern SEXP  R_dot_Generic;      /* ".Generic" */

/* Missing Values - others from Arith.h */
#define NA_STRING	R_NaString
LibExtern SEXP	R_NaString;	    /* NA_STRING as a CHARSXP */
LibExtern SEXP	R_BlankString;	    /* "" as a CHARSXP */
LibExtern SEXP	R_BlankScalarString;/* "" as a STRSXP */

/* srcref related functions */
R_DLL_EXPORT SEXP R_GetCurrentSrcref(int);
R_DLL_EXPORT SEXP R_GetSrcFilename(SEXP);

/*--- FUNCTIONS ------------------------------------------------------ */

/* Type Coercions of all kinds */

R_DLL_EXPORT SEXP Rf_asChar(SEXP);
R_DLL_EXPORT SEXP Rf_coerceVector(SEXP, SEXPTYPE);
R_DLL_EXPORT SEXP Rf_PairToVectorList(SEXP x);
R_DLL_EXPORT SEXP Rf_VectorToPairList(SEXP x);
R_DLL_EXPORT SEXP Rf_asCharacterFactor(SEXP x);
R_DLL_EXPORT int Rf_asLogical(SEXP x);
R_DLL_EXPORT int Rf_asInteger(SEXP x);
R_DLL_EXPORT double Rf_asReal(SEXP x);
R_DLL_EXPORT Rcomplex Rf_asComplex(SEXP x);
R_DLL_EXPORT Rboolean Rf_asRboolean(SEXP x);
R_DLL_EXPORT bool Rf_asBool(SEXP x);


// also included in R_ext/Rallocators.h
#ifndef R_ALLOCATOR_TYPE
#define R_ALLOCATOR_TYPE
typedef struct R_allocator R_allocator_t;
#endif


/* Other Internally Used Functions, excluding those which are inline-able*/

R_DLL_EXPORT char * Rf_acopy_string(const char *);
R_DLL_EXPORT SEXP Rf_alloc3DArray(SEXPTYPE, int, int, int);
R_DLL_EXPORT SEXP Rf_allocArray(SEXPTYPE, SEXP);
R_DLL_EXPORT SEXP Rf_allocMatrix(SEXPTYPE, int, int);
R_DLL_EXPORT SEXP Rf_allocLang(int);
R_DLL_EXPORT SEXP Rf_allocList(int);
R_DLL_EXPORT SEXP Rf_allocS4Object(void);
// next is not documented but generated by inlined calls to Rf_allocVector
//SEXP Rf_allocVector3(SEXPTYPE, R_xlen_t, R_allocator_t*);
R_DLL_EXPORT R_xlen_t Rf_any_duplicated(SEXP x, Rboolean from_last); // unique.c
R_DLL_EXPORT R_xlen_t Rf_any_duplicated3(SEXP x, SEXP incomp, Rboolean from_last); // unique.c
R_DLL_EXPORT SEXP R_class(SEXP);
R_DLL_EXPORT SEXP Rf_classgets(SEXP, SEXP);
R_DLL_EXPORT SEXP Rf_cons(SEXP, SEXP);
R_DLL_EXPORT void Rf_copyMatrix(SEXP, SEXP, Rboolean); // duplicate.c
R_DLL_EXPORT void Rf_copyListMatrix(SEXP, SEXP, Rboolean); // duplicate.c
R_DLL_EXPORT void Rf_copyMostAttrib(SEXP, SEXP);
R_DLL_EXPORT void Rf_copyVector(SEXP, SEXP);
R_DLL_EXPORT void Rf_defineVar(SEXP, SEXP, SEXP);
R_DLL_EXPORT SEXP Rf_dimgets(SEXP, SEXP);
R_DLL_EXPORT SEXP Rf_dimnamesgets(SEXP, SEXP);
R_DLL_EXPORT SEXP Rf_duplicate(SEXP);
R_DLL_EXPORT SEXP Rf_shallow_duplicate(SEXP);
/* the next really should not be here and is also in Defn.h */
R_DLL_EXPORT SEXP Rf_duplicated(SEXP, Rboolean); // duplicate.c
R_DLL_EXPORT SEXP Rf_eval(SEXP, SEXP);
R_DLL_EXPORT SEXP Rf_findFun(SEXP, SEXP);
R_DLL_EXPORT Rboolean R_existsVarInFrame(SEXP, SEXP);
R_DLL_EXPORT SEXP R_getVar(SEXP, SEXP, Rboolean); // envir.c
R_DLL_EXPORT SEXP R_getVarEx(SEXP, SEXP, Rboolean, SEXP); // envir.c
R_DLL_EXPORT void R_removeVarFromFrame(SEXP, SEXP);
R_DLL_EXPORT SEXP Rf_getAttrib(SEXP, SEXP);
R_DLL_EXPORT SEXP Rf_GetArrayDimnames(SEXP);
R_DLL_EXPORT SEXP Rf_GetColNames(SEXP);
R_DLL_EXPORT void Rf_GetMatrixDimnames(SEXP, SEXP*, SEXP*, const char**, const char**);
R_DLL_EXPORT SEXP Rf_GetOption1(SEXP);
//int Rf_GetOptionDigits(void);
R_DLL_EXPORT int Rf_GetOptionWidth(void);
R_DLL_EXPORT SEXP Rf_GetRowNames(SEXP);
//void Rf_gsetVar(SEXP, SEXP, SEXP);
R_DLL_EXPORT SEXP Rf_install(const char *);
R_DLL_EXPORT SEXP Rf_installChar(SEXP);
//SEXP Rf_installNoTrChar(SEXP);
R_DLL_EXPORT SEXP Rf_installTrChar(SEXP);
R_DLL_EXPORT Rboolean Rf_isOrdered(SEXP); // util.c
R_DLL_EXPORT Rboolean Rf_isUnordered(SEXP); // util.c
R_DLL_EXPORT Rboolean Rf_isUnsorted(SEXP, Rboolean); // sort.c
R_DLL_EXPORT Rboolean R_isTRUE(SEXP); // util.c
R_DLL_EXPORT SEXP Rf_lengthgets(SEXP, R_len_t);
R_DLL_EXPORT SEXP Rf_xlengthgets(SEXP, R_xlen_t);
R_DLL_EXPORT SEXP R_lsInternal3(SEXP, Rboolean, Rboolean); // envir.c
R_DLL_EXPORT SEXP R_envSymbols(SEXP env); // envir.c
R_DLL_EXPORT SEXP Rf_match(SEXP, SEXP, int);
R_DLL_EXPORT Rboolean Rf_pmatch(SEXP, SEXP, Rboolean);
R_DLL_EXPORT Rboolean Rf_psmatch(const char *, const char *, Rboolean);
R_DLL_EXPORT SEXP Rf_namesgets(SEXP, SEXP);
R_DLL_EXPORT SEXP Rf_mkChar(const char *);
R_DLL_EXPORT SEXP Rf_mkCharLen(const char *, int);
R_DLL_EXPORT int Rf_ncols(SEXP);
R_DLL_EXPORT int Rf_nrows(SEXP);
R_DLL_EXPORT SEXP Rf_nthcdr(SEXP, int);

R_DLL_EXPORT SEXP R_ParseEvalString(const char *, SEXP);
R_DLL_EXPORT SEXP R_ParseString(const char *);
R_DLL_EXPORT void Rf_PrintValue(SEXP);
#ifndef INLINE_PROTECT
R_DLL_EXPORT SEXP Rf_protect(SEXP);
#endif
R_DLL_EXPORT SEXP Rf_setAttrib(SEXP, SEXP, SEXP);
R_DLL_EXPORT void Rf_setVar(SEXP, SEXP, SEXP);
R_DLL_EXPORT SEXPTYPE Rf_str2type(const char *);
R_DLL_EXPORT Rboolean Rf_StringBlank(SEXP); // util.c
//SEXP Rf_substitute(SEXP,SEXP);
R_DLL_EXPORT SEXP Rf_topenv(SEXP, SEXP);
R_DLL_EXPORT const char * Rf_translateChar(SEXP);
R_DLL_EXPORT const char * Rf_translateCharUTF8(SEXP);
R_DLL_EXPORT const char * Rf_type2char(SEXPTYPE);
//const char * R_typeToChar(SEXP);
#ifdef USE_TYPE2CHAR_2
//const char * R_typeToChar2(SEXP, SEXPTYPE);
#endif
//SEXP Rf_type2rstr(SEXPTYPE);
R_DLL_EXPORT SEXP Rf_type2str(SEXPTYPE);
R_DLL_EXPORT SEXP Rf_type2str_nowarn(SEXPTYPE);
#ifndef INLINE_PROTECT
R_DLL_EXPORT void Rf_unprotect(int);
#endif
R_DLL_EXPORT void Rf_unprotect_ptr(SEXP);

#ifndef INLINE_PROTECT
R_DLL_EXPORT void R_ProtectWithIndex(SEXP, PROTECT_INDEX *);
R_DLL_EXPORT void R_Reprotect(SEXP, PROTECT_INDEX);
#endif
R_DLL_EXPORT SEXP R_tryEval(SEXP, SEXP, int *);
R_DLL_EXPORT SEXP R_tryEvalSilent(SEXP, SEXP, int *);
R_DLL_EXPORT SEXP R_GetCurrentEnv(void);

R_DLL_EXPORT Rboolean Rf_isS4(SEXP); // objects.c
R_DLL_EXPORT SEXP Rf_asS4(SEXP, Rboolean, int); // objects.c
//SEXP Rf_S3Class(SEXP);
//int Rf_isBasicClass(const char *);

/* cetype_t is an identifier reseved by POSIX, but it is
   well established as public.  Could remap by a #define though */
typedef enum {
    CE_NATIVE = 0,
    CE_UTF8   = 1,
    CE_LATIN1 = 2,
    CE_BYTES  = 3,
    CE_SYMBOL = 5,
    CE_ANY    =99
} cetype_t;

R_DLL_EXPORT cetype_t Rf_getCharCE(SEXP);
R_DLL_EXPORT Rboolean Rf_charIsASCII(SEXP); // sysutils.c
R_DLL_EXPORT Rboolean Rf_charIsUTF8(SEXP);  // sysutils.c
R_DLL_EXPORT Rboolean Rf_charIsLatin1(SEXP); // sysutils.c
R_DLL_EXPORT SEXP Rf_mkCharCE(const char *, cetype_t);
R_DLL_EXPORT SEXP Rf_mkCharLenCE(const char *, int, cetype_t);
R_DLL_EXPORT const char *Rf_reEnc(const char *x, cetype_t ce_in, cetype_t ce_out, int subst);

#ifdef __MAIN__
#undef extern
#undef LibExtern
#endif

/* Calling a function with arguments evaluated */
R_DLL_EXPORT SEXP R_forceAndCall(SEXP e, int n, SEXP rho);

/* External pointer interface */
R_DLL_EXPORT SEXP R_MakeExternalPtr(void *p, SEXP tag, SEXP prot);
R_DLL_EXPORT void *R_ExternalPtrAddr(SEXP s);
R_DLL_EXPORT SEXP R_ExternalPtrTag(SEXP s);
R_DLL_EXPORT SEXP R_ExternalPtrProtected(SEXP s);
R_DLL_EXPORT void R_ClearExternalPtr(SEXP s);
R_DLL_EXPORT void R_SetExternalPtrAddr(SEXP s, void *p);
R_DLL_EXPORT void R_SetExternalPtrTag(SEXP s, SEXP tag);
R_DLL_EXPORT void R_SetExternalPtrProtected(SEXP s, SEXP p);
// Added in R 3.4.0
R_DLL_EXPORT SEXP R_MakeExternalPtrFn(DL_FUNC p, SEXP tag, SEXP prot);
R_DLL_EXPORT DL_FUNC R_ExternalPtrAddrFn(SEXP s);

/* Finalization interface */
typedef void (*R_CFinalizer_t)(SEXP);
R_DLL_EXPORT void R_RegisterFinalizer(SEXP s, SEXP fun); 
R_DLL_EXPORT void R_RegisterCFinalizer(SEXP s, R_CFinalizer_t fun); // memory,c
R_DLL_EXPORT void R_RegisterFinalizerEx(SEXP s, SEXP fun, Rboolean onexit); // memory,c
R_DLL_EXPORT void R_RegisterCFinalizerEx(SEXP s, R_CFinalizer_t fun, Rboolean onexit);  // memory,c
R_DLL_EXPORT void R_RunPendingFinalizers(void);

/* Weak reference interface */
R_DLL_EXPORT SEXP R_MakeWeakRef(SEXP key, SEXP val, SEXP fin, Rboolean onexit);  // memory,c
R_DLL_EXPORT SEXP R_MakeWeakRefC(SEXP key, SEXP val, R_CFinalizer_t fin, Rboolean onexit);  // memory,c
R_DLL_EXPORT SEXP R_WeakRefKey(SEXP w);
R_DLL_EXPORT SEXP R_WeakRefValue(SEXP w);
R_DLL_EXPORT void R_RunWeakRefFinalizer(SEXP w);

R_DLL_EXPORT SEXP R_ClosureExpr(SEXP);
R_DLL_EXPORT SEXP R_BytecodeExpr(SEXP e);

/* Protected evaluation */
R_DLL_EXPORT Rboolean R_ToplevelExec(void (*fun)(void *), void *data); // context.c
R_DLL_EXPORT SEXP R_ExecWithCleanup(SEXP (*fun)(void *), void *data,
		       void (*cleanfun)(void *), void *cleandata);
R_DLL_EXPORT SEXP R_tryCatch(SEXP (*)(void *), void *,       /* body closure*/
		SEXP,                           /* condition classes (STRSXP) */
		SEXP (*)(SEXP, void *), void *, /* handler closure */
		void (*)(void *), void *);      /* finally closure */
R_DLL_EXPORT SEXP R_tryCatchError(SEXP (*)(void *), void *,        /* body closure*/
		     SEXP (*)(SEXP, void *), void *); /* handler closure */
R_DLL_EXPORT SEXP R_withCallingErrorHandler(SEXP (*)(void *), void *, /* body closure*/
			       SEXP (*)(SEXP, void *), void *); /* handler closure */
R_DLL_EXPORT SEXP R_MakeUnwindCont(void);
NORET R_DLL_EXPORT void R_ContinueUnwind(SEXP cont);
R_DLL_EXPORT SEXP R_UnwindProtect(SEXP (*fun)(void *data), void *data,
                     void (*cleanfun)(void *data, Rboolean jump),
                     void *cleandata, SEXP cont); // context.c

/* Environment and Binding Features */
typedef enum {
    R_BindingTypeUnbound = 0,  // Unbound in this environment
    R_BindingTypeValue = 1,    // Direct value binding
    R_BindingTypeMissing = 2,  // Missing argument
    R_BindingTypeDelayed = 3,  // Delayed (promise)
    R_BindingTypeForced = 4,   // Forced (promise)
    R_BindingTypeActive = 5,   // Active binding
} R_BindingType_t;

R_DLL_EXPORT R_BindingType_t R_GetBindingType(SEXP sym, SEXP env);

R_DLL_EXPORT SEXP R_NewEnv(SEXP, int, int);
R_DLL_EXPORT Rboolean R_IsPackageEnv(SEXP rho); // envir.c
R_DLL_EXPORT SEXP R_PackageEnvName(SEXP rho);
//SEXP R_FindPackageEnv(SEXP info);
R_DLL_EXPORT Rboolean R_IsNamespaceEnv(SEXP rho); // envir.c
R_DLL_EXPORT SEXP R_NamespaceEnvSpec(SEXP rho);
R_DLL_EXPORT SEXP R_FindNamespace(SEXP info);
R_DLL_EXPORT SEXP R_getRegisteredNamespace(const char *name);
R_DLL_EXPORT void R_LockEnvironment(SEXP env, Rboolean bindings);
R_DLL_EXPORT Rboolean R_EnvironmentIsLocked(SEXP env); // envir.c
R_DLL_EXPORT void R_LockBinding(SEXP sym, SEXP env);
R_DLL_EXPORT void R_unLockBinding(SEXP sym, SEXP env);
R_DLL_EXPORT void R_MakeDelayedBinding(SEXP sym, SEXP expr, SEXP evalEnv, SEXP env);
R_DLL_EXPORT void R_MakeForcedBinding(SEXP sym, SEXP expr, SEXP value, SEXP env);
R_DLL_EXPORT void R_MakeMissingBinding(SEXP sym, SEXP env);
R_DLL_EXPORT void R_MakeActiveBinding(SEXP sym, SEXP fun, SEXP env);
R_DLL_EXPORT Rboolean R_BindingIsLocked(SEXP sym, SEXP env); // envir.c
R_DLL_EXPORT Rboolean R_BindingIsActive(SEXP sym, SEXP env); // envir.c
R_DLL_EXPORT SEXP R_ActiveBindingFunction(SEXP sym, SEXP env);
R_DLL_EXPORT SEXP R_ForcedBindingExpression(SEXP sym, SEXP env);
R_DLL_EXPORT SEXP R_DelayedBindingExpression(SEXP sym, SEXP env);
R_DLL_EXPORT SEXP R_DelayedBindingEnvironment(SEXP sym, SEXP env);
//Rboolean R_HasFancyBindings(SEXP rho); // envir.c

/* Dots interface */
typedef enum {
    R_DotTypeValue = 0,
    R_DotTypeMissing = 1,
    R_DotTypeDelayed = 2,
    R_DotTypeForced = 3
} R_DotType_t;

R_DLL_EXPORT SEXP R_findDotsEnv(SEXP env);
R_DLL_EXPORT Rboolean R_DotsExist(SEXP env);
R_DLL_EXPORT int R_DotsLength(SEXP env);
R_DLL_EXPORT SEXP R_DotsNames(SEXP env);
R_DLL_EXPORT SEXP R_DotsElt(int i, SEXP env);

R_DLL_EXPORT R_DotType_t R_GetDotType(int i, SEXP env);
R_DLL_EXPORT SEXP R_DotDelayedExpression(int i, SEXP env);
R_DLL_EXPORT SEXP R_DotDelayedEnvironment(int i, SEXP env);
R_DLL_EXPORT SEXP R_DotForcedExpression(int i, SEXP env);

/* ../main/errors.c : */
/* needed for R_load/savehistory handling in front ends */
NORET R_DLL_EXPORT void Rf_errorcall(SEXP, const char *, ...) R_PRINTF_FORMAT(2, 3);
R_DLL_EXPORT void Rf_warningcall(SEXP, const char *, ...) R_PRINTF_FORMAT(2, 3);
R_DLL_EXPORT void Rf_warningcall_immediate(SEXP, const char *, ...) R_PRINTF_FORMAT(2, 3);

/* Save/Load Interface */
#define R_XDR_DOUBLE_SIZE 8
#define R_XDR_INTEGER_SIZE 4

typedef void *R_pstream_data_t;

typedef enum {
    R_pstream_any_format,
    R_pstream_ascii_format,
    R_pstream_binary_format,
    R_pstream_xdr_format,
    R_pstream_asciihex_format
} R_pstream_format_t;

typedef struct R_outpstream_st *R_outpstream_t;
struct R_outpstream_st {
    R_pstream_data_t data;
    R_pstream_format_t type;
    int version;
    void (*OutChar)(R_outpstream_t, int);
    void (*OutBytes)(R_outpstream_t, void *, int);
    SEXP (*OutPersistHookFunc)(SEXP, SEXP);
    SEXP OutPersistHookData;
};

typedef struct R_inpstream_st *R_inpstream_t;
#define R_CODESET_MAX 63
struct R_inpstream_st {
    R_pstream_data_t data;
    R_pstream_format_t type;
    int (*InChar)(R_inpstream_t);
    void (*InBytes)(R_inpstream_t, void *, int);
    SEXP (*InPersistHookFunc)(SEXP, SEXP);
    SEXP InPersistHookData;
    char native_encoding[R_CODESET_MAX + 1];
    void *nat2nat_obj;
    void *nat2utf8_obj;
};

R_DLL_EXPORT void R_InitInPStream(R_inpstream_t stream, R_pstream_data_t data,
		     R_pstream_format_t type,
		     int (*inchar)(R_inpstream_t),
		     void (*inbytes)(R_inpstream_t, void *, int),
		     SEXP (*phook)(SEXP, SEXP), SEXP pdata);
R_DLL_EXPORT void R_InitOutPStream(R_outpstream_t stream, R_pstream_data_t data,
		      R_pstream_format_t type, int version,
		      void (*outchar)(R_outpstream_t, int),
		      void (*outbytes)(R_outpstream_t, void *, int),
		      SEXP (*phook)(SEXP, SEXP), SEXP pdata);

#ifdef __cplusplus
R_DLL_EXPORT void R_InitFileInPStream(R_inpstream_t stream, std::FILE *fp,
			 R_pstream_format_t type,
			 SEXP (*phook)(SEXP, SEXP), SEXP pdata);
R_DLL_EXPORT void R_InitFileOutPStream(R_outpstream_t stream, std::FILE *fp,
			  R_pstream_format_t type, int version,
			  SEXP (*phook)(SEXP, SEXP), SEXP pdata);
#else
R_DLL_EXPORT void R_InitFileInPStream(R_inpstream_t stream, FILE *fp,
			 R_pstream_format_t type,
			 SEXP (*phook)(SEXP, SEXP), SEXP pdata);
R_DLL_EXPORT void R_InitFileOutPStream(R_outpstream_t stream, FILE *fp,
			  R_pstream_format_t type, int version,
			  SEXP (*phook)(SEXP, SEXP), SEXP pdata);
#endif

#ifdef NEED_CONNECTION_PSTREAMS
/* The connection interface is not available to packages.  To
   allow limited use of connection pointers this defines the opaque
   pointer type. */
#ifndef HAVE_RCONNECTION_TYPEDEF
typedef struct Rconn  *Rconnection;
#define HAVE_RCONNECTION_TYPEDEF
#endif
void R_InitConnOutPStream(R_outpstream_t stream, Rconnection con,
			  R_pstream_format_t type, int version,
			  SEXP (*phook)(SEXP, SEXP), SEXP pdata);
void R_InitConnInPStream(R_inpstream_t stream,  Rconnection con,
			 R_pstream_format_t type,
			 SEXP (*phook)(SEXP, SEXP), SEXP pdata);
#endif

R_DLL_EXPORT void R_Serialize(SEXP s, R_outpstream_t ops);
R_DLL_EXPORT SEXP R_Unserialize(R_inpstream_t ips);

/* slot management (in attrib.c) */
R_DLL_EXPORT SEXP R_do_slot(SEXP obj, SEXP name);
R_DLL_EXPORT SEXP R_do_slot_assign(SEXP obj, SEXP name, SEXP value);
R_DLL_EXPORT int R_has_slot(SEXP obj, SEXP name);
/* S3-S4 class (inheritance), attrib.c */
//SEXP R_S4_extends(SEXP klass, SEXP useTable);

/* class definition, new objects (objects.c) */
R_DLL_EXPORT SEXP R_do_MAKE_CLASS(const char *what);
R_DLL_EXPORT SEXP R_getClassDef  (const char *what);
//SEXP R_getClassDef_R(SEXP what);
//Rboolean R_has_methods_attached(void);
//Rboolean R_isVirtualClass(SEXP class_def, SEXP env);
//Rboolean R_extends  (SEXP class1, SEXP class2, SEXP env);
R_DLL_EXPORT SEXP R_do_new_object(SEXP class_def);
/* supporting  a C-level version of  is(., .) : */
//int R_check_class_and_super(SEXP x, const char **valid, SEXP rho);
R_DLL_EXPORT int R_check_class_etc      (SEXP x, const char **valid);

/* preserve objects across GCs */
R_DLL_EXPORT void R_PreserveObject(SEXP);
R_DLL_EXPORT void R_ReleaseObject(SEXP);

R_DLL_EXPORT SEXP R_NewPreciousMSet(int);
R_DLL_EXPORT void R_PreserveInMSet(SEXP x, SEXP mset);
R_DLL_EXPORT void R_ReleaseFromMSet(SEXP x, SEXP mset);

/* Shutdown actions */
R_DLL_EXPORT void R_dot_Last(void);		/* in main.c */
R_DLL_EXPORT void R_RunExitFinalizers(void);	/* in memory.c */

/* R_compute_identical:  C version of identical() function
   The third arg to R_compute_identical() consists of bitmapped flags for non-default options:
   currently the first 4 default to TRUE, so the flag is set for FALSE values:
   1 = !NUM_EQ              = IDENT_NUM_AS_BITS
   2 = !SINGLE_NA           = IDENT_NA_AS_BITS
   4 = !ATTR_AS_SET         = IDENT_ATTR_BY_ORDER
   8 = !IGNORE_BYTECODE     = IDENT_USE_BYTECODE
  16 = !IGNORE_ENV          = IDENT_USE_CLOENV
  32 = !IGNORE_SRCREF       = IDENT_USE_SRCREF
  64                        = IDENT_EXTPTR_AS_REF
  Default from R's default: 16 = IDENT_USE_CLOENV
*/
#define IDENT_NUM_AS_BITS      1
#define IDENT_NA_AS_BITS       2
#define IDENT_ATTR_BY_ORDER    4
#define IDENT_USE_BYTECODE     8
#define IDENT_USE_CLOENV      16
#define IDENT_USE_SRCREF      32
#define IDENT_EXTPTR_AS_REF   64
R_DLL_EXPORT Rboolean R_compute_identical(SEXP, SEXP, int); // identical.c

//SEXP R_body_no_src(SEXP x); // body(x) without "srcref" etc, ../main/utils.c

/* C version of R's  indx <- order(..., na.last, decreasing) :
   e.g.  arglist = Rf_lang2(x,y)  or  Rf_lang3(x,y,z) 

   In sort.c
*/
R_DLL_EXPORT void R_orderVector (int *indx, int n, SEXP arglist, Rboolean nalast, Rboolean decreasing);
// C version of R's  indx <- order(x, na.last, decreasing) :
R_DLL_EXPORT void R_orderVector1(int *indx, int n, SEXP x,       Rboolean nalast, Rboolean decreasing);

#ifndef R_NO_REMAP
#define acopy_string		Rf_acopy_string
#define addMissingVarsToNewEnv	Rf_addMissingVarsToNewEnv
#define alloc3DArray            Rf_alloc3DArray
#define allocArray		Rf_allocArray
#define allocFormalsList2	Rf_allocFormalsList2
#define allocFormalsList3	Rf_allocFormalsList3
#define allocFormalsList4	Rf_allocFormalsList4
#define allocFormalsList5	Rf_allocFormalsList5
#define allocFormalsList6	Rf_allocFormalsList6
#define allocLang		Rf_allocLang
#define allocList		Rf_allocList
#define allocMatrix		Rf_allocMatrix
#define allocS4Object		Rf_allocS4Object
#define allocSExp		Rf_allocSExp
#define allocVector		Rf_allocVector
#define allocVector3		Rf_allocVector3
#define any_duplicated		Rf_any_duplicated
#define any_duplicated3		Rf_any_duplicated3
#define applyClosure		Rf_applyClosure
#define arraySubscript		Rf_arraySubscript
#define asBool			Rf_asBool
#define asChar			Rf_asChar
#define asCharacterFactor	Rf_asCharacterFactor
#define asComplex		Rf_asComplex
#define asInteger		Rf_asInteger
#define asLogical		Rf_asLogical
#define asLogical2		Rf_asLogical2
#define asRboolean		Rf_asRboolean
#define asReal			Rf_asReal
#define asS4			Rf_asS4
#define charIsASCII		Rf_charIsASCII
#define charIsUTF8		Rf_charIsUTF8
#define charIsLatin1		Rf_charIsLatin1
#define classgets		Rf_classgets
#define coerceVector		Rf_coerceVector
#define conformable		Rf_conformable
#define cons			Rf_cons
#define fixSubset3Args		Rf_fixSubset3Args
#define copyListMatrix		Rf_copyListMatrix
#define copyMatrix		Rf_copyMatrix
#define copyMostAttrib		Rf_copyMostAttrib
#define copyVector		Rf_copyVector
#define countContexts		Rf_countContexts
#define CreateTag		Rf_CreateTag
#define defineVar		Rf_defineVar
#define dimgets			Rf_dimgets
#define dimnamesgets		Rf_dimnamesgets
#define DropDims                Rf_DropDims
#define duplicate		Rf_duplicate
#define duplicated		Rf_duplicated
#define elt			Rf_elt
#define errorcall		Rf_errorcall
#define eval			Rf_eval
#define ExtractSubset		Rf_ExtractSubset
#define findFun			Rf_findFun
#define findFun3		Rf_findFun3
#define findFunctionForBody	Rf_findFunctionForBody
#define findVar			Rf_findVar
#define findVarInFrame		Rf_findVarInFrame
#define findVarInFrame3		Rf_findVarInFrame3
#define FixupDigits		Rf_FixupDigits
#define FixupWidth		Rf_FixupWidth
#define GetArrayDimnames	Rf_GetArrayDimnames
#define getAttrib		Rf_getAttrib
#define getCharCE		Rf_getCharCE
#define GetColNames		Rf_GetColNames
#define GetMatrixDimnames	Rf_GetMatrixDimnames
#define GetOption1		Rf_GetOption1
#define GetOptionDigits		Rf_GetOptionDigits
#define GetOptionWidth		Rf_GetOptionWidth
#define GetRowNames		Rf_GetRowNames
#define gsetVar			Rf_gsetVar
#define inherits		Rf_inherits
#define install			Rf_install
#define installChar		Rf_installTrChar
#define installNoTrChar		Rf_installNoTrChar
#define installTrChar		Rf_installTrChar
#define installDDVAL		Rf_installDDVAL
#define installS3Signature	Rf_installS3Signature
#define isArray			Rf_isArray
#define isBasicClass            Rf_isBasicClass
#define isComplex		Rf_isComplex
#define isDataFrame		Rf_isDataFrame
#define isEnvironment		Rf_isEnvironment
#define isExpression		Rf_isExpression
#define isFactor		Rf_isFactor
// #define isFree			Rf_isFree
#define isFunction		Rf_isFunction
#define isInteger		Rf_isInteger
#define isLanguage		Rf_isLanguage
#define isList			Rf_isList
#define isLogical		Rf_isLogical
#define isSymbol		Rf_isSymbol
#define isMatrix		Rf_isMatrix
#define isNewList		Rf_isNewList
#define isNull			Rf_isNull
#define isNumeric		Rf_isNumeric
#define isNumber		Rf_isNumber
#define isObject		Rf_isObject
#define isOrdered		Rf_isOrdered
#define isPairList		Rf_isPairList
#define isPrimitive		Rf_isPrimitive
#define isReal			Rf_isReal
#define isS4			Rf_isS4
#define isScalarString		Rf_isScalarString
#define isString		Rf_isString
#define isTs			Rf_isTs
#define isUnmodifiedSpecSym	Rf_isUnmodifiedSpecSym
#define isUnordered		Rf_isUnordered
#define isUnsorted		Rf_isUnsorted
#define isUserBinop		Rf_isUserBinop
#define isValidString		Rf_isValidString
#define isValidStringF		Rf_isValidStringF
#define isVector		Rf_isVector
#define isVectorAtomic		Rf_isVectorAtomic
#define isVectorizable		Rf_isVectorizable
#define isVectorList		Rf_isVectorList
#define lang1			Rf_lang1
#define lang2			Rf_lang2
#define lang3			Rf_lang3
#define lang4			Rf_lang4
#define lang5			Rf_lang5
#define lang6			Rf_lang6
#define lastElt			Rf_lastElt
#define lazy_duplicate		Rf_lazy_duplicate
#define lcons			Rf_lcons
#define length(x)		Rf_length(x)
#define lengthgets		Rf_lengthgets
#define list1			Rf_list1
#define list2			Rf_list2
#define list3			Rf_list3
#define list4			Rf_list4
#define list5			Rf_list5
#define list6			Rf_list6
#define listAppend		Rf_listAppend
#define match			Rf_match
#define matchE			Rf_matchE
#define mkChar			Rf_mkChar
#define mkCharCE		Rf_mkCharCE
#define mkCharLen		Rf_mkCharLen
#define mkCharLenCE		Rf_mkCharLenCE
#define mkNamed			Rf_mkNamed
#define mkString		Rf_mkString
#define namesgets		Rf_namesgets
#define ncols			Rf_ncols
#define nlevels			Rf_nlevels
#define NonNullStringMatch	Rf_NonNullStringMatch
#define nrows			Rf_nrows
#define nthcdr			Rf_nthcdr
#define PairToVectorList	Rf_PairToVectorList
#define pmatch			Rf_pmatch
#define psmatch			Rf_psmatch
#define PrintValue		Rf_PrintValue
#define printwhere		Rf_printwhere
#define protect			Rf_protect
#define readS3VarsFromFrame	Rf_readS3VarsFromFrame
#define reEnc			Rf_reEnc
#define reEnc3			Rf_reEnc3
#define reEnc4			Rf_reEnc4
#define S3Class                 Rf_S3Class
#define ScalarComplex		Rf_ScalarComplex
#define ScalarInteger		Rf_ScalarInteger
#define ScalarLogical		Rf_ScalarLogical
#define ScalarReal		Rf_ScalarReal
#define ScalarString		Rf_ScalarString
#define ScalarRaw		Rf_ScalarRaw
#define setAttrib		Rf_setAttrib
//#define setSVector		Rf_setSVector
#define setVar			Rf_setVar
#define shallow_duplicate	Rf_shallow_duplicate
#define str2type		Rf_str2type
#define stringSuffix		Rf_stringSuffix
#define stringPositionTr	Rf_stringPositionTr
#define StringBlank		Rf_StringBlank
#define substitute		Rf_substitute
#define topenv		        Rf_topenv
#define translateChar		Rf_translateChar
#define translateChar0		Rf_translateChar0
#define translateCharUTF8      	Rf_translateCharUTF8
#define type2char		Rf_type2char
#define type2rstr		Rf_type2rstr
#define type2str		Rf_type2str
#define type2str_nowarn		Rf_type2str_nowarn
#define unprotect		Rf_unprotect
#define unprotect_ptr		Rf_unprotect_ptr
#define VectorToPairList	Rf_VectorToPairList
#define warningcall		Rf_warningcall
#define warningcall_immediate	Rf_warningcall_immediate
#define xlength(x)		Rf_xlength(x)
#define xlengthgets		Rf_xlengthgets

#endif

/* Defining NO_RINLINEDFUNS disables use to simulate platforms where
   this is not available */
#if ! (defined(CALLED_FROM_DEFN_H) && !defined(__MAIN__) && (defined(COMPILING_R) || ( __GNUC__ && !defined(__INTEL_COMPILER) )) && (defined(COMPILING_R) || !defined(NO_RINLINEDFUNS)))
/* need remapped names here for use with R_NO_REMAP */

/*
   These are the public inlinable functions that are provided in
   Rinlinedfuns.h It is *essential* that these do not appear in any
   other header file, with or without the Rf_ prefix.
*/
R_DLL_EXPORT SEXP     Rf_allocVector(SEXPTYPE, R_xlen_t);
//Rboolean Rf_conformable(SEXP, SEXP);
R_DLL_EXPORT SEXP	 Rf_elt(SEXP, int);
R_DLL_EXPORT Rboolean Rf_inherits(SEXP, const char *);
R_DLL_EXPORT Rboolean Rf_isArray(SEXP);
R_DLL_EXPORT Rboolean Rf_isDataFrame(SEXP);
R_DLL_EXPORT Rboolean Rf_isFactor(SEXP);
R_DLL_EXPORT Rboolean Rf_isFunction(SEXP);
R_DLL_EXPORT Rboolean Rf_isInteger(SEXP);
R_DLL_EXPORT Rboolean Rf_isLanguage(SEXP);
R_DLL_EXPORT Rboolean Rf_isList(SEXP);
R_DLL_EXPORT Rboolean Rf_isMatrix(SEXP);
R_DLL_EXPORT Rboolean Rf_isNewList(SEXP);
R_DLL_EXPORT Rboolean Rf_isNumber(SEXP);
R_DLL_EXPORT Rboolean Rf_isNumeric(SEXP);
R_DLL_EXPORT Rboolean Rf_isPairList(SEXP);
R_DLL_EXPORT Rboolean Rf_isPrimitive(SEXP);
R_DLL_EXPORT Rboolean Rf_isScalarString(SEXP);
R_DLL_EXPORT Rboolean Rf_isTs(SEXP);
R_DLL_EXPORT Rboolean Rf_isVector(SEXP);
R_DLL_EXPORT Rboolean Rf_isVectorAtomic(SEXP);
R_DLL_EXPORT Rboolean Rf_isVectorList(SEXP);
R_DLL_EXPORT Rboolean Rf_isVectorizable(SEXP);
R_DLL_EXPORT SEXP	 Rf_lang1(SEXP);
R_DLL_EXPORT SEXP	 Rf_lang2(SEXP, SEXP);
R_DLL_EXPORT SEXP	 Rf_lang3(SEXP, SEXP, SEXP);
R_DLL_EXPORT SEXP	 Rf_lang4(SEXP, SEXP, SEXP, SEXP);
R_DLL_EXPORT SEXP	 Rf_lang5(SEXP, SEXP, SEXP, SEXP, SEXP);
R_DLL_EXPORT SEXP	 Rf_lang6(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
R_DLL_EXPORT SEXP	 Rf_lastElt(SEXP);
R_DLL_EXPORT SEXP	 Rf_lcons(SEXP, SEXP);
R_DLL_EXPORT R_len_t  Rf_length(SEXP);
R_DLL_EXPORT SEXP	 Rf_list1(SEXP);
R_DLL_EXPORT SEXP	 Rf_list2(SEXP, SEXP);
R_DLL_EXPORT SEXP	 Rf_list3(SEXP, SEXP, SEXP);
R_DLL_EXPORT SEXP	 Rf_list4(SEXP, SEXP, SEXP, SEXP);
R_DLL_EXPORT SEXP	 Rf_list5(SEXP, SEXP, SEXP, SEXP, SEXP);
R_DLL_EXPORT SEXP	 Rf_list6(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
R_DLL_EXPORT SEXP	 Rf_listAppend(SEXP, SEXP);
R_DLL_EXPORT SEXP	 Rf_mkNamed(SEXPTYPE, const char **);
R_DLL_EXPORT SEXP	 Rf_mkString(const char *);
R_DLL_EXPORT int	 Rf_nlevels(SEXP);
//int	 Rf_stringPositionTr(SEXP, const char *);
R_DLL_EXPORT SEXP	 Rf_ScalarComplex(Rcomplex);
R_DLL_EXPORT SEXP	 Rf_ScalarInteger(int);
R_DLL_EXPORT SEXP	 Rf_ScalarLogical(int);
R_DLL_EXPORT SEXP	 Rf_ScalarRaw(Rbyte);
R_DLL_EXPORT SEXP	 Rf_ScalarReal(double);
R_DLL_EXPORT SEXP	 Rf_ScalarString(SEXP);
R_DLL_EXPORT R_xlen_t  Rf_xlength(SEXP);
R_DLL_EXPORT R_xlen_t  (XLENGTH)(SEXP x);
//int LENGTH_EX(SEXP x, const char *file, int line);
//R_xlen_t XLENGTH_EX(SEXP x);
# ifdef INLINE_PROTECT
R_DLL_EXPORT SEXP Rf_protect(SEXP);
R_DLL_EXPORT void Rf_unprotect(int);
R_DLL_EXPORT void R_ProtectWithIndex(SEXP, PROTECT_INDEX *);
R_DLL_EXPORT void R_Reprotect(SEXP, PROTECT_INDEX);
# endif
R_DLL_EXPORT SEXP (CAR)(SEXP e);
R_DLL_EXPORT const void *(DATAPTR_RO)(SEXP x);
R_DLL_EXPORT const void *(DATAPTR_OR_NULL)(SEXP x);
R_DLL_EXPORT const int *(LOGICAL_OR_NULL)(SEXP x);
R_DLL_EXPORT const int *(INTEGER_OR_NULL)(SEXP x);
R_DLL_EXPORT const double *(REAL_OR_NULL)(SEXP x);
R_DLL_EXPORT const Rcomplex *(COMPLEX_OR_NULL)(SEXP x);
R_DLL_EXPORT const Rbyte *(RAW_OR_NULL)(SEXP x);
R_DLL_EXPORT int (INTEGER_ELT)(SEXP x, R_xlen_t i);
R_DLL_EXPORT double (REAL_ELT)(SEXP x, R_xlen_t i);
R_DLL_EXPORT int (LOGICAL_ELT)(SEXP x, R_xlen_t i);
R_DLL_EXPORT Rcomplex (COMPLEX_ELT)(SEXP x, R_xlen_t i);
R_DLL_EXPORT Rbyte (RAW_ELT)(SEXP x, R_xlen_t i);
R_DLL_EXPORT SEXP (STRING_ELT)(SEXP x, R_xlen_t i);
R_DLL_EXPORT void SET_LOGICAL_ELT(SEXP x, R_xlen_t i, int v);
R_DLL_EXPORT void SET_INTEGER_ELT(SEXP x, R_xlen_t i, int v);
R_DLL_EXPORT void SET_REAL_ELT(SEXP x, R_xlen_t i, double v);
R_DLL_EXPORT void SET_COMPLEX_ELT(SEXP x, R_xlen_t i, Rcomplex v);
R_DLL_EXPORT void SET_RAW_ELT(SEXP x, R_xlen_t i, Rbyte v);

/* ALTREP support */
R_DLL_EXPORT SEXP ALTREP_CLASS(SEXP x);
R_DLL_EXPORT SEXP R_altrep_data1(SEXP x);
R_DLL_EXPORT SEXP R_altrep_data2(SEXP x);
R_DLL_EXPORT void R_set_altrep_data1(SEXP x, SEXP v);
R_DLL_EXPORT void R_set_altrep_data2(SEXP x, SEXP v);
R_DLL_EXPORT SEXP R_altrep_class_name(SEXP x);     // CAR(ATTRIB(ALTREP_CLASS(x)))
R_DLL_EXPORT SEXP R_altrep_class_package(SEXP x);  // CADR(ATTRIB(ALTREP_CLASS(x)))
#endif

R_DLL_EXPORT int (ALTREP)(SEXP x);

/* ALTREP sorting support */
enum {SORTED_DECR_NA_1ST = -2,
      SORTED_DECR = -1,
      UNKNOWN_SORTEDNESS = INT_MIN, /*INT_MIN is NA_INTEGER! */
      SORTED_INCR = 1,
      SORTED_INCR_NA_1ST = 2,
      KNOWN_UNSORTED = 0};
#define KNOWN_SORTED(sorted) (sorted == SORTED_DECR ||			\
			      sorted == SORTED_INCR ||			\
			      sorted == SORTED_DECR_NA_1ST ||		\
			      sorted == SORTED_INCR_NA_1ST)

#define KNOWN_NA_1ST(sorted) (sorted == SORTED_INCR_NA_1ST ||	\
			      sorted == SORTED_DECR_NA_1ST)

#define KNOWN_INCR(sorted) (sorted == SORTED_INCR ||		\
			    sorted == SORTED_INCR_NA_1ST)

#define KNOWN_DECR(sorted) (sorted == SORTED_DECR ||	\
			    sorted == SORTED_DECR_NA_1ST)


/* ====================== experimental API entry points ================= */

    
/* Experimental C interface for experimental hash table support */

/* try to allow some type checking */
typedef struct { SEXP cell; } R_hashtab_type;

/* hash table types */
#define HT_TYPE_IDENTICAL 0
#define HT_TYPE_ADDRESS   1

/* public C interface */
R_DLL_EXPORT R_hashtab_type R_asHashtable(SEXP h);
R_DLL_EXPORT SEXP R_HashtabSEXP(R_hashtab_type  h);
R_DLL_EXPORT int R_isHashtable(SEXP h);
    R_DLL_EXPORT R_hashtab_type R_mkhashtab(int type, int /*K*/);
R_DLL_EXPORT SEXP R_gethash(R_hashtab_type h, SEXP key, SEXP nomatch);
R_DLL_EXPORT SEXP R_sethash(R_hashtab_type h, SEXP key, SEXP value);
R_DLL_EXPORT int R_remhash(R_hashtab_type h, SEXP key);
R_DLL_EXPORT int R_numhash(R_hashtab_type h);
R_DLL_EXPORT int R_typhash(R_hashtab_type h);
R_DLL_EXPORT SEXP R_maphash(R_hashtab_type h, SEXP FUN);
R_DLL_EXPORT SEXP R_maphashC(R_hashtab_type h, SEXP (*FUN)(SEXP, SEXP, void *), void *data);
R_DLL_EXPORT void R_clrhash(R_hashtab_type h);

/* Highly experimental resizable vector support */
R_DLL_EXPORT bool R_isResizable(SEXP x);
R_DLL_EXPORT R_xlen_t R_maxLength(SEXP x);
R_DLL_EXPORT void R_resizeVector(SEXP x, R_xlen_t newlen);
R_DLL_EXPORT SEXP R_allocResizableVector(SEXPTYPE type, R_xlen_t maxlen);
R_DLL_EXPORT SEXP R_duplicateAsResizable(SEXP x);

/* Attribute support */
R_DLL_EXPORT SEXP R_mapAttrib(SEXP x, SEXP (*FUN)(SEXP, SEXP, void *), void *data);
R_DLL_EXPORT SEXP R_getAttributes(SEXP x);
R_DLL_EXPORT R_xlen_t R_getAttribCount(SEXP x);
R_DLL_EXPORT SEXP R_getAttribNames(SEXP x);
R_DLL_EXPORT bool R_hasAttrib(SEXP x, SEXP name);
R_DLL_EXPORT R_xlen_t R_nrow(SEXP x); 
R_DLL_EXPORT R_xlen_t R_ncol(SEXP x);

// formerly used in rlang
#define BODY_EXPR(e) R_ClosureExpr(e)

// used by BioC::matter; marked as @eapifun for now
R_DLL_EXPORT SEXP R_tryWrap(SEXP);

R_DLL_EXPORT const char *R_curErrorBuf(void); // used by Rserve
R_DLL_EXPORT int (IS_SCALAR)(SEXP x, int type);

/* formerly used in a couple of packages but should probably be dropped */
#define error_return(msg)	{ Rf_error(msg);	   return R_NilValue; }
#define errorcall_return(cl,msg){ Rf_errorcall(cl, msg);   return R_NilValue; }

#ifdef ENABLE_LEGACY_NONAPI
# define ENABLE_LEGACY_NONAPI_FUNS
# define ENABLE_LEGACY_NONAPI_VARS
#endif

#ifdef ENABLE_LEGACY_NONAPI_VARS
# ifndef __MAIN__
extern SEXP R_NamespaceRegistry; /* Registry for registered namespaces */
# endif
#endif

#ifdef ENABLE_LEGACY_NONAPI_FUNS
R_DLL_EXPORT SEXP (ATTRIB)(SEXP x);
R_DLL_EXPORT void SET_ATTRIB(SEXP x, SEXP v);
R_DLL_EXPORT SEXP Rf_findVar(SEXP, SEXP);
R_DLL_EXPORT SEXP Rf_findVarInFrame(SEXP, SEXP);

R_DLL_EXPORT SEXP (PRENV)(SEXP x);

R_DLL_EXPORT SEXP Rf_allocSExp(SEXPTYPE);
R_DLL_EXPORT SEXP R_PromiseExpr(SEXP);
#ifndef PREXPR
#define PREXPR(e) R_PromiseExpr(e)
#endif

R_DLL_EXPORT void (SET_OBJECT)(SEXP x, int v); // used by Rcpp (not?), Matrix and more

// temporatily add these declarations and unhide until until BioC catches up
R_DLL_EXPORT int (IS_S4_OBJECT)(SEXP x); // used in chopsticks, SharedObject
R_DLL_EXPORT void (SET_S4_OBJECT)(SEXP x); //used in chopsticks, SharedObject
R_DLL_EXPORT void (UNSET_S4_OBJECT)(SEXP x); // used in SharedObject
R_DLL_EXPORT SEXP R_data_class(SEXP , Rboolean); // used in chopsticks
R_DLL_EXPORT int  (OBJECT)(SEXP x);  // used in dang via tidyCpp, used in SharedObject
R_DLL_EXPORT int  (ENVFLAGS)(SEXP x);  // used in GOfuncR
R_DLL_EXPORT void (SET_ENVFLAGS)(SEXP x, int v);  // used in GOfuncR
R_DLL_EXPORT SEXP *(STRING_PTR)(SEXP x); // used in matter

#if ! (defined(CALLED_FROM_DEFN_H) && !defined(__MAIN__) && (defined(COMPILING_R) || ( __GNUC__ && !defined(__INTEL_COMPILER) )) && (defined(COMPILING_R) || !defined(NO_RINLINEDFUNS)))
R_DLL_EXPORT void *(DATAPTR)(SEXP x); // used in COMPASS matter SharedObject
#endif
#endif

#ifdef __cplusplus
}
#endif

#endif /* R_INTERNALS_H_ */
