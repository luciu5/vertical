#define R_NO_REMAP
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>
#include <R_ext/Visibility.h>

/* All indices come from the R layout and start at one. Check before
   conversion so a missing index cannot cause integer overflow. */
static R_xlen_t position(int id, R_xlen_t n)
{
    if (id < 1 || id > n)
        Rf_error("Network index out of range");
    return id - 1;
}

/* Add invoice revenue to product profits in the original contract order.
   Inactive edges have no contribution, including when a buyer exits. */
static SEXP receipts(SEXP base, SEXP used, SEXP input, SEXP price, SEXP flow)
{
    R_xlen_t ne = XLENGTH(input), n = XLENGTH(base);
    if (TYPEOF(base) != REALSXP || TYPEOF(used) != INTSXP ||
        TYPEOF(input) != INTSXP || TYPEOF(price) != REALSXP ||
        TYPEOF(flow) != REALSXP || XLENGTH(price) != ne || XLENGTH(flow) != ne)
        Rf_error("Invalid network revenue inputs");

    SEXP ans = PROTECT(Rf_duplicate(base));
    const int *edge = INTEGER(used), *seller = INTEGER(input);
    const double *w = REAL(price), *x = REAL(flow);
    double *profit = REAL(ans);
    for (R_xlen_t r = 0; r < XLENGTH(used); ++r) {
        R_xlen_t k = position(edge[r], ne);
        profit[position(seller[k], n)] += w[k] * x[k];
    }
    UNPROTECT(1);
    return ans;
}

/* Matrix plus sparse triplets. Multiple categories or customers of a
   shared quote can contribute to the same product/control pair. */
static SEXP add_entries(SEXP base, SEXP row, SEXP column, SEXP value)
{
    R_xlen_t count = XLENGTH(value);
    if (TYPEOF(base) != REALSXP || !Rf_isMatrix(base) ||
        TYPEOF(row) != INTSXP || TYPEOF(column) != INTSXP ||
        TYPEOF(value) != REALSXP || XLENGTH(row) != count ||
        XLENGTH(column) != count)
        Rf_error("Invalid network derivative entries");

    R_xlen_t n = Rf_nrows(base), nc = Rf_ncols(base);
    SEXP ans = PROTECT(Rf_duplicate(base));
    const int *i = INTEGER(row), *j = INTEGER(column);
    const double *v = REAL(value);
    double *a = REAL(ans);
    for (R_xlen_t r = 0; r < count; ++r)
        a[position(i[r], n) + n * position(j[r], nc)] += v[r];
    UNPROTECT(1);
    return ans;
}

/* For each sale i -> j, add w_ij h_ij dq_j/dz to the revenue slope
   of i. Only the controls entering i's owner's selling or bargaining
   conditions are read downstream. Keep the full dq for reporting. */
static SEXP add_sales(SEXP base, SEXP used, SEXP input, SEXP output,
                      SEXP weights, SEXP dq, SEXP controls)
{
    if (TYPEOF(base) != REALSXP || !Rf_isMatrix(base) ||
        TYPEOF(dq) != REALSXP || !Rf_isMatrix(dq) ||
        TYPEOF(used) != INTSXP || TYPEOF(input) != INTSXP ||
        TYPEOF(output) != INTSXP || TYPEOF(weights) != REALSXP ||
        TYPEOF(controls) != VECSXP)
        Rf_error("Invalid network sales derivatives");
    R_xlen_t ne = XLENGTH(input), n = Rf_nrows(base), nc = Rf_ncols(base);
    if (XLENGTH(output) != ne || XLENGTH(weights) != ne ||
        XLENGTH(controls) != n || Rf_nrows(dq) != n || Rf_ncols(dq) != nc)
        Rf_error("Inconsistent network sales dimensions");

    for (R_xlen_t i = 0; i < n; ++i) {
        SEXP ids = VECTOR_ELT(controls, i);
        if (TYPEOF(ids) != INTSXP)
            Rf_error("Invalid network control indices");
        for (R_xlen_t t = 0; t < XLENGTH(ids); ++t)
            position(INTEGER(ids)[t], nc);
    }

    SEXP ans = PROTECT(Rf_duplicate(base));
    const int *edge = INTEGER(used), *seller = INTEGER(input), *buyer = INTEGER(output);
    const double *w = REAL(weights), *q = REAL(dq);
    double *a = REAL(ans);
    for (R_xlen_t r = 0; r < XLENGTH(used); ++r) {
        if ((r & 65535) == 0) R_CheckUserInterrupt();
        R_xlen_t k = position(edge[r], ne);
        R_xlen_t i = position(seller[k], n), j = position(buyer[k], n);
        SEXP ids = VECTOR_ELT(controls, i);
        const int *cols = INTEGER(ids);
        for (R_xlen_t t = 0; t < XLENGTH(ids); ++t) {
            R_xlen_t offset = n * (cols[t] - 1);
            a[i + offset] += w[k] * q[j + offset];
        }
    }
    UNPROTECT(1);
    return ans;
}

static const R_CallMethodDef calls[] = {
    {"receipts", (DL_FUNC) &receipts, 5},
    {"add_entries", (DL_FUNC) &add_entries, 4},
    {"add_sales", (DL_FUNC) &add_sales, 7},
    {NULL, NULL, 0}
};

void attribute_visible R_init_vertical(DllInfo *dll)
{
    R_registerRoutines(dll, NULL, calls, NULL, NULL);
    R_useDynamicSymbols(dll, FALSE);
    R_forceSymbols(dll, TRUE);
}
