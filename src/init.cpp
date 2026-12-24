// Native routine registration options.

#include <Rcpp.h>
#include <R_ext/Rdynload.h>

// Native routines are reachable only through their registered symbol
// objects, never by a character name lookup.
// [[Rcpp::init]]
void ggplot3d_force_symbols(DllInfo* dll) {
  R_forceSymbols(dll, TRUE);
}
