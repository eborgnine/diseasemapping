#include "geostatsp.h"
#ifdef _OPENMP
#include <omp.h>
#endif

/* Cap the OpenMP team after Matrix/terra may already have started the runtime.
 * Env vars such as OMP_THREAD_LIMIT set in .onLoad are too late and can deadlock
 * LLVM libomp on the CRAN fedora-clang builder. */
SEXP setOpenmpThreads(SEXP nThreads)
{
	int n = asInteger(nThreads);
	if (n < 1)
		n = 1;
#ifdef _OPENMP
	omp_set_num_threads(n);
#endif
	return R_NilValue;
}
