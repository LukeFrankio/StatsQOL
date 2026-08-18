// qs.h shim: uses R saveRDS/readRDS (no qs2 R_GetCCallable required at runtime).
// Placed in RcppDeepState/include/ so harnesses compile without the qs package.
#ifndef QS_COMPAT_H
#define QS_COMPAT_H
#include <R.h>
#include <Rinternals.h>
namespace qs {
inline void c_qsave(SEXP x, const std::string& file,
    const std::string& p = "high", const std::string& a = "zstd",
    int c = 3, int s = 15, bool h = true, int n = 1) {
  SEXP call = PROTECT(Rf_lang3(Rf_install("saveRDS"), x, Rf_mkString(file.c_str())));
  int err = 0;
  R_tryEval(call, R_GlobalEnv, &err);
  UNPROTECT(1);
}
inline SEXP c_qread(const std::string& file, bool v = false, int n = 1) {
  SEXP call = PROTECT(Rf_lang2(Rf_install("readRDS"), Rf_mkString(file.c_str())));
  int err = 0;
  SEXP r = R_tryEval(call, R_GlobalEnv, &err);
  UNPROTECT(1);
  return err ? R_NilValue : r;
}
} // namespace qs
#endif // QS_COMPAT_H
