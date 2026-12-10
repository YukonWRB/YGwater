#define R_NO_REMAP
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>
#include <R_ext/Visibility.h>

#include <algorithm>
#include <cmath>
#include <cstring>

namespace {

double window_median(double* buffer, int size) {
    double* middle = buffer + size / 2;
    std::nth_element(buffer, middle, buffer + size);
    if (size % 2 != 0) {
        return *middle;
    }
    const long double lower = *std::max_element(buffer, middle);
    return static_cast<double>((lower + *middle) / 2.0L);
}

} // namespace

extern "C" SEXP continuous_rolling_outliers(SEXP values, SEXP window) {
    const R_xlen_t size = XLENGTH(values);
    const int width = INTEGER(window)[0];
    const double* y = REAL(values);
    SEXP result = PROTECT(Rf_allocVector(LGLSXP, size));
    int* outlier = LOGICAL(result);
    if (size < width) {
        std::fill_n(outlier, size, NA_LOGICAL);
        UNPROTECT(1);
        return result;
    }

    double* buffer = reinterpret_cast<double*>(R_alloc(width, sizeof(double)));
    double* deviations = reinterpret_cast<double*>(R_alloc(width, sizeof(double)));
    // zoo aligns even centered windows one observation further to the right.
    const int center = (width - 1) / 2;
    const R_xlen_t last = size - width;
    int usable_windows = 0;
    for (R_xlen_t start = 0; start <= last; ++start) {
        if (start % 32768 == 0) {
            R_CheckUserInterrupt();
        }
        int count = 0;
        for (int j = 0; j < width; ++j) {
            if (!ISNAN(y[start + j])) {
                buffer[count++] = y[start + j];
            }
        }
        double median = NA_REAL;
        double threshold = NA_REAL;
        if (count > 0) {
            if (usable_windows < 2) {
                ++usable_windows;
            }
            median = window_median(buffer, count);
            for (int j = 0; j < count; ++j) {
                deviations[j] = std::fabs(buffer[j] - median);
            }
            threshold = 5.0 * (1.4826 * window_median(deviations, count));
        }

        // Extend the first and last complete windows over the edges.
        const R_xlen_t from = start == 0 ? 0 : start + center;
        const R_xlen_t to = start == last ? size - 1 : start + center;
        for (R_xlen_t i = from; i <= to; ++i) {
            outlier[i] = ISNAN(y[i]) || ISNAN(threshold) ?
                NA_LOGICAL : std::fabs(y[i] - median) > threshold;
        }
    }
    UNPROTECT(1);
    // Delegate zoo's interpolation error handling for degenerate inputs.
    return usable_windows < 2 ? R_NilValue : result;
}

extern "C" SEXP continuous_viewport_line_indices(SEXP values, SEXP bins, SEXP runs) {
    const int size = Rf_length(values);
    const double* y = REAL(values);
    const int* bin = INTEGER(bins);
    const int* run = INTEGER(runs);
    int* rows = reinterpret_cast<int*>(R_alloc(size, sizeof(int)));
    int* line_runs = reinterpret_cast<int*>(R_alloc(size, sizeof(int)));

    int used = 0;
    int line_run = 1;
    int group_run = 0;
    int first = -1;
    int last = -1;
    int low = -1;
    int high = -1;
    auto emit_group = [&]() {
        if (first == -1) {
            return;
        }
        int indices[] = {first, low, high, last};
        std::sort(indices, indices + 4);
        for (const int* row = indices; row != indices + 4; ++row) {
            if (row == indices || *row != *(row - 1)) {
                rows[used] = *row + 1;
                line_runs[used++] = group_run;
            }
        }
    };

    // Bins are contiguous within each sorted run. Keep the first occurrence of
    // tied extrema, and preserve row order and every missing-value break.
    for (int i = 0; i < size; ++i) {
        if (i % 65536 == 0) {
            R_CheckUserInterrupt();
        }
        if (i > 0 && (run[i] != run[i - 1] || ISNAN(y[i - 1]))) {
            ++line_run;
        }
        if (ISNAN(y[i])) {
            continue;
        }
        if (first == -1 || group_run != line_run || bin[first] != bin[i]) {
            emit_group();
            first = low = high = i;
            group_run = line_run;
        } else {
            if (y[i] < y[low]) {
                low = i;
            }
            if (y[i] > y[high]) {
                high = i;
            }
        }
        last = i;
    }
    emit_group();

    SEXP result = PROTECT(Rf_allocVector(VECSXP, 2));
    SEXP row_result = PROTECT(Rf_allocVector(INTSXP, used));
    SEXP run_result = PROTECT(Rf_allocVector(INTSXP, used));
    if (used > 0) {
        std::memcpy(INTEGER(row_result), rows, used * sizeof(int));
        std::memcpy(INTEGER(run_result), line_runs, used * sizeof(int));
    }
    SET_VECTOR_ELT(result, 0, row_result);
    SET_VECTOR_ELT(result, 1, run_result);
    UNPROTECT(3);
    return result;
}

static const R_CallMethodDef call_methods[] = {
    {"C_continuous_rolling_outliers", (DL_FUNC) &continuous_rolling_outliers, 2},
    {"C_continuous_viewport_line_indices", (DL_FUNC) &continuous_viewport_line_indices, 3},
    {nullptr, nullptr, 0}
};

extern "C" void attribute_visible R_init_YGwater(DllInfo* dll) {
    R_registerRoutines(dll, nullptr, call_methods, nullptr, nullptr);
    R_useDynamicSymbols(dll, FALSE);
    R_forceSymbols(dll, TRUE);
}
