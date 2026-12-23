/*
 *  R : A Computer Language for Statistical Data Analysis
 *  Copyright (C) 1998, 1999, 2007  Guido Masarotto and Brian Ripley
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

#include <R_ext/Visibility.h>

R_DLL_EXPORT int optopenfile(const char *fname);
R_DLL_EXPORT void optclosefile(void);
R_DLL_EXPORT char *optfile(void);
R_DLL_EXPORT int optline(void);
R_DLL_EXPORT int optread(char *opt[], const char sep);
