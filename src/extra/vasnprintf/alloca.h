/* For the gnulib sources in this directory: mingw-w64 has no <alloca.h>
   (gnulib would generate one). */

#ifndef R_VASNPRINTF_ALLOCA_H
#define R_VASNPRINTF_ALLOCA_H

#include <stddef.h>

#ifndef alloca
# define alloca __builtin_alloca
#endif

#endif /* not R_VASNPRINTF_ALLOCA_H */
