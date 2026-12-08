#include <stddef.h>
#include <stdlib.h>
#include <stdio.h>
#define _USE_MATH_DEFINES
#include <math.h>
#include <R.h>
#include <R_ext/Rdynload.h>

#define NORM_NONE 0
#define NORM_DURATIONS 1
#define NORM_FIXATIONS 2

/* NOTE: Is inlining equivalent to making this a macro?  Check out
 * always_inline (non-standard GCC feature).  According to the GCC manual it's
 * almost as fast as a macro (whatever that means). */
static inline double fmin3(double a, double b, double c)
{
    double t;
    t = (a <= b || isnan (b)) ? a : b;
    t = (t <= c || isnan (c)) ? t : c;
    return t;
}

double** create_matrix(int* ns, double* sd,
                       int* nt, double* td)
{

    double** d;
    double accumulator;
    int i, j;
    int m, n;
    n = *ns;
    m = *nt;

    d = malloc(sizeof(double*) * (n + 1));
    for (i=0; i <= n; i++)
        d[i] = malloc(sizeof(double) * (m + 1));

    /* initialize matrix */

    d[0][0] = 0.0;
    accumulator = 0.0;
    for (i=0; i < n; i++) {
        accumulator += sd[i];
        d[i+1][0] = accumulator;
    }
    accumulator = 0.0;
    for (j=0; j < m; j++) {
        accumulator += td[j];
        d[0][j+1] = accumulator;
    }

    return d;
}

void free_matrix(double** d, int* ns) {

    int i;

    for (i=0; i <= *ns; i++)
        free(d[i]);
    free(d);

}

/* 
 * Computes the similarity of two scanpaths.  Fixation sites are defined using
 * x and y coordinates.  ns is the number of fixations, sx is an array with the
 * x coordinates of the fixations (length *ns), sy are the y-coordinates, sd
 * the fixation durations (usually in milliseconds)
 * */
void cscasim(int* ns, double* slon, double* slat, double* sd,
             int* nt, double* tlon, double* tlat, double* td,
             double* modulator,
             double* result)
{
    double** d;
    double angle, mixer;
    double sa, sb, ta, tb;
    double cost;
    int i, j;
    int m, n;
    n = *ns;
    m = *nt;

    /* allocate memory for 2-d matrix: */
    d = create_matrix(ns, sd, nt, td);

    /* calculate scanpath dissimilarity: */

    /* loop over fixations in scanpath s: */
    for (i=0; i < n; i++) {
        /* loop over fixations in scanpath t: */
        for (j=0; j < m; j++) {

            /* calculating angle between fixation targets: */
            if (slon[i] == tlon[j] && slat[i] == tlat[j]) {
                angle = 0.0;
            } else {
                double dot;
                sa = slon[i] / (180/M_PI);
                ta = tlon[j] / (180/M_PI);
                sb = slat[i] / (180/M_PI);
                tb = tlat[j] / (180/M_PI);

                /* This formula is not terribly precise but the error is way
                 * smaller than the spatial noise in current eye trackers. */
                dot = sin(sb) * sin(tb) + cos(sb) * cos(tb) * cos(sa - ta);
                if (dot > 1.0) dot = 1.0;
                else if (dot < -1.0) dot = -1.0;
                angle = acos(dot) * (180/M_PI);
            }

            /* approximation of cortical magnification: */
            mixer = pow(*modulator, angle);

            /* cost for substitution: */
            cost = fabs(td[j] - sd[i]) * mixer +
                   (td[j] + sd[i])     * (1.0 - mixer);

            /* select optimal edit operation: */
            d[i+1][j+1] = fmin3(d[i][j+1] + sd[i],
                                d[i+1][j] + td[j],
                                d[i][j]   + cost);
        }
    }

    *result = d[n][m];

    /* free memory: */

    free_matrix(d, ns);

}

static void lonlat_to_unit_vec(int n, const double *lon, const double *lat,
                               double *ux, double *uy, double *uz)
{
    const double deg2rad = M_PI / 180.0;
    int i;
    for (i = 0; i < n; i++) {
        double a = lon[i] * deg2rad;
        double b = lat[i] * deg2rad;
        double cb = cos(b);
        ux[i] = cb * cos(a);
        uy[i] = cb * sin(a);
        uz[i] = sin(b);
    }
}

static int scanpaths_equal(int n,
                           const double *sux, const double *suy, const double *suz,
                           const double *sd,
                           const double *tux, const double *tuy, const double *tuz,
                           const double *td)
{
    int i;
    for (i = 0; i < n; i++) {
        if (sd[i] != td[i] ||
            sux[i] != tux[i] ||
            suy[i] != tuy[i] ||
            suz[i] != tuz[i]) {
            return 0;
        }
    }
    return 1;
}

static double cscasim_pair(int n,
                           const double *sux, const double *suy, const double *suz,
                           const double *sd,
                           int m,
                           const double *tux, const double *tuy, const double *tuz,
                           const double *td,
                           double modulator, double log_mod_deg,
                           double *row0, double *row1)
{
    const double rad2deg = 180.0 / M_PI;
    double *prev = row0;
    double *curr = row1;
    double *tmp;
    int i, j;

    prev[0] = 0.0;
    for (j = 0; j < m; j++) {
        prev[j + 1] = prev[j] + td[j];
    }

    if (modulator == 1.0) {
        for (i = 0; i < n; i++) {
            double sdi = sd[i];
            curr[0] = prev[0] + sdi;
            for (j = 0; j < m; j++) {
                double tdj = td[j];
                double cost = fabs(tdj - sdi);
                curr[j + 1] = fmin3(prev[j + 1] + sdi,
                                    curr[j]     + tdj,
                                    prev[j]     + cost);
            }
            tmp = prev; prev = curr; curr = tmp;
        }
    } else if (modulator == 0.0) {
        for (i = 0; i < n; i++) {
            double sdi = sd[i];
            double sx = sux[i], sy = suy[i], sz = suz[i];
            curr[0] = prev[0] + sdi;
            for (j = 0; j < m; j++) {
                double tdj = td[j];
                double cost;
                if ((sx == tux[j] && sy == tuy[j] && sz == tuz[j]) ||
                    (sx * tux[j] + sy * tuy[j] + sz * tuz[j] >= 1.0)) {
                    cost = fabs(tdj - sdi);
                } else {
                    cost = tdj + sdi;
                }
                curr[j + 1] = fmin3(prev[j + 1] + sdi,
                                    curr[j]     + tdj,
                                    prev[j]     + cost);
            }
            tmp = prev; prev = curr; curr = tmp;
        }
    } else if (modulator > 0.0) {
        for (i = 0; i < n; i++) {
            double sdi = sd[i];
            double sx = sux[i], sy = suy[i], sz = suz[i];
            curr[0] = prev[0] + sdi;
            for (j = 0; j < m; j++) {
                double tdj = td[j];
                double mixer, cost;
                if (sx == tux[j] && sy == tuy[j] && sz == tuz[j]) {
                    mixer = 1.0;
                } else {
                    double dot = sx * tux[j] + sy * tuy[j] + sz * tuz[j];
                    if (dot >= 1.0) {
                        mixer = 1.0;
                    } else {
                        if (dot < -1.0) dot = -1.0;
                        mixer = exp(log_mod_deg * acos(dot));
                    }
                }
                cost = fabs(tdj - sdi) * mixer +
                       (tdj + sdi)     * (1.0 - mixer);
                curr[j + 1] = fmin3(prev[j + 1] + sdi,
                                    curr[j]     + tdj,
                                    prev[j]     + cost);
            }
            tmp = prev; prev = curr; curr = tmp;
        }
    } else {
        for (i = 0; i < n; i++) {
            double sdi = sd[i];
            double sx = sux[i], sy = suy[i], sz = suz[i];
            curr[0] = prev[0] + sdi;
            for (j = 0; j < m; j++) {
                double tdj = td[j];
                double angle, mixer, cost;
                if (sx == tux[j] && sy == tuy[j] && sz == tuz[j]) {
                    angle = 0.0;
                } else {
                    double dot = sx * tux[j] + sy * tuy[j] + sz * tuz[j];
                    if (dot > 1.0) dot = 1.0;
                    else if (dot < -1.0) dot = -1.0;
                    angle = acos(dot) * rad2deg;
                }
                mixer = pow(modulator, angle);
                cost = fabs(tdj - sdi) * mixer +
                       (tdj + sdi)     * (1.0 - mixer);
                curr[j + 1] = fmin3(prev[j + 1] + sdi,
                                    curr[j]     + tdj,
                                    prev[j]     + cost);
            }
            tmp = prev; prev = curr; curr = tmp;
        }
    }

    return prev[m];
}

void cscasim_all(int *starts, int *lens, int *n_paths, int *n_fix,
                 double *lon, double *lat, double *dur,
                 double *modulator, int *normalize,
                 double *result)
{
    int np = *n_paths;
    int nf = *n_fix;
    double mod = *modulator;
    int norm = *normalize;
    double log_mod_deg = (mod > 0.0) ? log(mod) * (180.0 / M_PI) : 0.0;
    double *ux, *uy, *uz, *tdur, *row0, *row1;
    int i, j, max_len = 0;

    if (np <= 0)
        return;

    for (i = 0; i < np; i++) {
        if (starts[i] < 0 || lens[i] < 0 || starts[i] > nf - lens[i])
            Rf_error("Invalid scanpath slice bounds.");
        if (lens[i] > max_len)
            max_len = lens[i];
    }

    if (np == 1) {
        result[0] = 0.0;
        return;
    }

    ux   = (double *) R_alloc((size_t) (nf > 0 ? nf : 1), sizeof(double));
    uy   = (double *) R_alloc((size_t) (nf > 0 ? nf : 1), sizeof(double));
    uz   = (double *) R_alloc((size_t) (nf > 0 ? nf : 1), sizeof(double));
    tdur = (double *) R_alloc((size_t) np, sizeof(double));
    row0 = (double *) R_alloc((size_t) (max_len + 1), sizeof(double));
    row1 = (double *) R_alloc((size_t) (max_len + 1), sizeof(double));

    lonlat_to_unit_vec(nf, lon, lat, ux, uy, uz);

    for (i = 0; i < np; i++) {
        int s0 = starts[i];
        int sl = lens[i];
        double sum = 0.0;
        for (j = 0; j < sl; j++)
            sum += dur[s0 + j];
        tdur[i] = sum;
        result[(size_t) i + (size_t) i * (size_t) np] = 0.0;
    }

    for (i = 0; i < np - 1; i++) {
        int s0 = starts[i];
        int sl = lens[i];
        R_CheckUserInterrupt();
        for (j = i + 1; j < np; j++) {
            int t0 = starts[j];
            int tl = lens[j];
            double val;
            if (sl == tl &&
                scanpaths_equal(sl,
                                ux + s0, uy + s0, uz + s0, dur + s0,
                                ux + t0, uy + t0, uz + t0, dur + t0)) {
                val = 0.0;
            } else {
                val = cscasim_pair(sl,
                                   ux + s0, uy + s0, uz + s0, dur + s0,
                                   tl,
                                   ux + t0, uy + t0, uz + t0, dur + t0,
                                   mod, log_mod_deg, row0, row1);
                if (norm == NORM_DURATIONS) {
                    val /= (tdur[i] + tdur[j]);
                } else if (norm == NORM_FIXATIONS) {
                    val /= (sl + tl);
                }
            }
            result[(size_t) i + (size_t) j * (size_t) np] = val;
            result[(size_t) j + (size_t) i * (size_t) np] = val;
        }
    }
}

void cscasim_cross(int *s_starts, int *s_lens, int *n_s, int *n_fix_s,
                   double *s_lon, double *s_lat, double *s_dur,
                   int *t_starts, int *t_lens, int *n_t, int *n_fix_t,
                   double *t_lon, double *t_lat, double *t_dur,
                   double *modulator, int *normalize,
                   double *result)
{
    int ns = *n_s;
    int nt = *n_t;
    int nfs = *n_fix_s;
    int nft = *n_fix_t;
    double mod = *modulator;
    int norm = *normalize;
    double log_mod_deg = (mod > 0.0) ? log(mod) * (180.0 / M_PI) : 0.0;
    double *sux, *suy, *suz, *stdur;
    double *tux, *tuy, *tuz, *ttdur;
    double *row0, *row1;
    int i, j, max_t = 0;

    if (ns <= 0 || nt <= 0)
        return;

    for (i = 0; i < ns; i++) {
        if (s_starts[i] < 0 || s_lens[i] < 0 || s_starts[i] > nfs - s_lens[i])
            Rf_error("Invalid scanpath slice bounds for first set.");
    }
    for (j = 0; j < nt; j++) {
        if (t_starts[j] < 0 || t_lens[j] < 0 || t_starts[j] > nft - t_lens[j])
            Rf_error("Invalid scanpath slice bounds for second set.");
        if (t_lens[j] > max_t)
            max_t = t_lens[j];
    }

    sux   = (double *) R_alloc((size_t) (nfs > 0 ? nfs : 1), sizeof(double));
    suy   = (double *) R_alloc((size_t) (nfs > 0 ? nfs : 1), sizeof(double));
    suz   = (double *) R_alloc((size_t) (nfs > 0 ? nfs : 1), sizeof(double));
    stdur = (double *) R_alloc((size_t) ns, sizeof(double));

    tux   = (double *) R_alloc((size_t) (nft > 0 ? nft : 1), sizeof(double));
    tuy   = (double *) R_alloc((size_t) (nft > 0 ? nft : 1), sizeof(double));
    tuz   = (double *) R_alloc((size_t) (nft > 0 ? nft : 1), sizeof(double));
    ttdur = (double *) R_alloc((size_t) nt, sizeof(double));

    row0  = (double *) R_alloc((size_t) (max_t + 1), sizeof(double));
    row1  = (double *) R_alloc((size_t) (max_t + 1), sizeof(double));

    lonlat_to_unit_vec(nfs, s_lon, s_lat, sux, suy, suz);
    lonlat_to_unit_vec(nft, t_lon, t_lat, tux, tuy, tuz);

    for (i = 0; i < ns; i++) {
        int s0 = s_starts[i];
        int sl = s_lens[i];
        double sum = 0.0;
        for (j = 0; j < sl; j++)
            sum += s_dur[s0 + j];
        stdur[i] = sum;
    }
    for (j = 0; j < nt; j++) {
        int t0 = t_starts[j];
        int tl = t_lens[j];
        double sum = 0.0;
        for (i = 0; i < tl; i++)
            sum += t_dur[t0 + i];
        ttdur[j] = sum;
    }

    for (i = 0; i < ns; i++) {
        int s0 = s_starts[i];
        int sl = s_lens[i];
        R_CheckUserInterrupt();
        for (j = 0; j < nt; j++) {
            int t0 = t_starts[j];
            int tl = t_lens[j];
            double val;
            if (sl == tl &&
                scanpaths_equal(sl,
                                sux + s0, suy + s0, suz + s0, s_dur + s0,
                                tux + t0, tuy + t0, tuz + t0, t_dur + t0)) {
                val = 0.0;
            } else {
                val = cscasim_pair(sl,
                                   sux + s0, suy + s0, suz + s0, s_dur + s0,
                                   tl,
                                   tux + t0, tuy + t0, tuz + t0, t_dur + t0,
                                   mod, log_mod_deg, row0, row1);
                if (norm == NORM_DURATIONS) {
                    val /= (stdur[i] + ttdur[j]);
                } else if (norm == NORM_FIXATIONS) {
                    val /= (sl + tl);
                }
            }
            result[(size_t) i + (size_t) j * (size_t) ns] = val;
        }
    }
}

static const R_CMethodDef CEntries[] = {
    {"cscasim",       (DL_FUNC) &cscasim,       10},
    {"cscasim_all",   (DL_FUNC) &cscasim_all,   10},
    {"cscasim_cross", (DL_FUNC) &cscasim_cross, 17},
    {NULL, NULL, 0}
};

void R_init_scanpath(DllInfo *dll)
{
    R_registerRoutines(dll, CEntries, NULL, NULL, NULL);
    R_useDynamicSymbols(dll, FALSE);
}

/* vim:ts=4:sw=4
 * */
