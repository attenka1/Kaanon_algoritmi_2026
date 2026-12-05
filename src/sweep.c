#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>
#include <R_ext/Visibility.h>
#include <string.h>
#include <math.h>

/* The R evaluator supplies cumulative start/end counts at its own thresholds.
   Active rows are sorted by original row number, including at ties. */
static SEXP kaanon_active_rows(SEXP starts, SEXP ends, SEXP started, SEXP ended)
{
    R_xlen_t events = XLENGTH(started);
    int start_at = 0, end_at = 0, size = 0;
    int rows[16];
    const int *start_ids = INTEGER(starts), *end_ids = INTEGER(ends);
    const int *start_counts = INTEGER(started), *end_counts = INTEGER(ended);
    SEXP result = PROTECT(allocVector(VECSXP, events));

    for (R_xlen_t k = 0; k < events; ++k) {
        while (start_at < start_counts[k]) {
            int row = start_ids[start_at++];
            if (size == 16) {
                UNPROTECT(1);
                return R_NilValue;
            }
            int i = size++;
            while (i > 0 && rows[i - 1] > row) {
                rows[i] = rows[i - 1];
                --i;
            }
            rows[i] = row;
        }
        while (end_at < end_counts[k]) {
            int row = end_ids[end_at++];
            for (int i = 0; i < size; ++i) {
                if (rows[i] != row)
                    continue;
                --size;
                memmove(rows + i, rows + i + 1, (size - i) * sizeof(int));
                break;
            }
        }
        SEXP active = PROTECT(allocVector(INTSXP, size));
        memcpy(INTEGER(active), rows, size * sizeof(int));
        SET_VECTOR_ELT(result, k, active);
        UNPROTECT(1);
    }
    UNPROTECT(1);
    return result;
}

/* One pass for the common monophonic pair without dissonance exceptions. */
static SEXP kaanon_pair_rules(SEXP left, SEXP right, SEXP pitch, SEXP ends,
                             SEXP events, SEXP times, SEXP allowed, SEXP flags,
                             SEXP tolerance)
{
    const int *left_rows = INTEGER(left), *right_rows = INTEGER(right);
    const int *event_ids = INTEGER(events), *intervals = LOGICAL(allowed);
    const int *rules = LOGICAL(flags);
    const double *end_times = REAL(ends), *event_times = REAL(times);
    double gap = asReal(tolerance) + 1e-8;
    SEXP numeric_pitch = PROTECT(coerceVector(pitch, REALSXP));
    const double *pitches = REAL(numeric_pitch);
    R_xlen_t size = XLENGTH(events);
    SEXP result = PROTECT(allocVector(INTSXP, size));
    int *violations = INTEGER(result);
    double previous_p = 0, previous_q = 0, previous_end = 0;
    int previous_interval = -1;

    for (R_xlen_t i = 0; i < size; ++i) {
        int a = left_rows[i] - 1, b = right_rows[i] - 1;
        double p = pitches[a], q = pitches[b];
        int interval = ((int) fabs(q - p)) % 12;
        int penalty = rules[0] && !intervals[interval] ? 1 : 0;
        if (rules[1] && p < q)
            penalty |= 2;
        if (rules[2] && i > 0 && interval == previous_interval &&
            (interval == 0 || interval == 7) && (p - previous_p) * (q - previous_q) > 0 &&
            event_times[event_ids[i] - 1] - previous_end <= gap)
            penalty |= 4;
        violations[i] = penalty;
        previous_p = p;
        previous_q = q;
        previous_interval = interval;
        previous_end = end_times[a] < end_times[b] ? end_times[a] : end_times[b];
    }
    UNPROTECT(2);
    return result;
}

static const R_CallMethodDef call_methods[] = {
    {"C_kaanon_active_rows", (DL_FUNC) &kaanon_active_rows, 4},
    {"C_kaanon_pair_rules", (DL_FUNC) &kaanon_pair_rules, 9},
    {NULL, NULL, 0}
};

void attribute_visible R_init_kaanon(DllInfo *dll)
{
    R_registerRoutines(dll, NULL, call_methods, NULL, NULL);
    R_useDynamicSymbols(dll, FALSE);
    R_forceSymbols(dll, TRUE);
}
