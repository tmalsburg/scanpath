library(scanpath)

scasim_fast <- scanpath:::scasim_fast

check_equal_mat <- function(a, b, tol = 1e-11) {
  stopifnot(
    is.matrix(a), is.matrix(b),
    identical(dim(a), dim(b)),
    identical(rownames(a), rownames(b)),
    identical(colnames(a), colnames(b)),
    max(abs(a - b)) <= tol
  )
}

data(eyemovements)

# 1. Exact agreement with scasim() across modulators and normalizations
for (mod in c(0, 0.5, 0.83, 1)) {
  for (norm in list(FALSE, "durations", "fixations")) {
    d_ref  <- scasim(eyemovements, duration ~ x + y | trial,
                     512, 384, 60, 1/30, modulator = mod, normalize = norm)
    d_fast <- scasim_fast(eyemovements, duration ~ x + y | trial,
                          512, 384, 60, 1/30, modulator = mod, normalize = norm)
    check_equal_mat(d_fast, d_ref)
    stopifnot(all(diag(d_fast) == 0), isSymmetric(d_fast))
  }
}

# 2. Cross-set comparisons (data2 + custom formula2)
s1 <- subset(eyemovements, trial %in% c(1, 3, 5, 9))
s2 <- subset(eyemovements, trial %in% c(2, 3, 8))
s2_renamed <- data.frame(
  dur = s2$duration,
  px = s2$x,
  py = s2$y,
  tr = s2$trial
)
for (mod in c(0, 0.83, 1)) {
  for (norm in list(FALSE, "durations", "fixations")) {
    d_ref  <- scasim(s1, duration ~ x + y | trial, 512, 384, 60, 1/30,
                     modulator = mod, data2 = s2_renamed,
                     formula2 = dur ~ px + py | tr, normalize = norm)
    d_fast <- scasim_fast(s1, duration ~ x + y | trial, 512, 384, 60, 1/30,
                          modulator = mod, data2 = s2_renamed,
                          formula2 = dur ~ px + py | tr, normalize = norm)
    check_equal_mat(d_fast, d_ref)
    stopifnot(d_fast["3", "3"] == 0)
  }
}

# 3. Agreement with pure-R rscasim()
t1 <- subset(eyemovements, trial == 1)
t9 <- subset(eyemovements, trial == 9)
a19 <- rscasim(t1, t9, duration ~ x + y | trial, 512, 384, 60, 1/30)
d_all <- scasim_fast(eyemovements, duration ~ x + y | trial, 512, 384, 60, 1/30)
stopifnot(abs(d_all["1", "9"] - sum(a19$cost)) <= 1e-11)

# 4. Non-contiguous/interleaved rows, unsorted character IDs, and unused factor levels
set.seed(42)
n_trials <- 12
lens <- c(1, 2, 5, 1, 15, 8, 3, 12, 6, 4, 9, 2)
trial_names <- paste0("t", c(10, 2, 1, 12, 3, 11, 4, 5, 6, 7, 8, 9))
rows <- do.call(rbind, Map(function(nm, k) {
  data.frame(
    trial = rep(nm, k),
    x = sample(c(100, 256, 512, 700, 900), k, replace = TRUE),
    y = sample(c(100, 384, 600), k, replace = TRUE),
    duration = sample(50:400, k, replace = TRUE),
    stringsAsFactors = FALSE
  )
}, trial_names, lens))

# Interleave rows while preserving within-trial chronological order
interleave_idx <- order(ave(seq_len(nrow(rows)), rows$trial, FUN = seq_along))
rows_interleaved <- rows[interleave_idx, ]

d_ref_char  <- scasim(rows_interleaved, duration ~ x + y | trial, 512, 384, 60, 1/30)
d_fast_char <- scasim_fast(rows_interleaved, duration ~ x + y | trial, 512, 384, 60, 1/30)
check_equal_mat(d_fast_char, d_ref_char)

rows_factor <- rows_interleaved
rows_factor$trial <- factor(rows_factor$trial,
                            levels = c("unused_a", rev(trial_names), "unused_b"))
d_ref_fac  <- scasim(rows_factor, duration ~ x + y | trial, 512, 384, 60, 1/30)
d_fast_fac <- scasim_fast(rows_factor, duration ~ x + y | trial, 512, 384, 60, 1/30)
check_equal_mat(d_fast_fac, d_ref_fac)

# 5. Identical coordinates with different durations (tests acos clamping / exact angle 0)
same_xy <- data.frame(
  trial = c(1, 1, 2, 2),
  x = c(330, 492, 330, 492),
  y = c(381, 382, 381, 382),
  duration = c(100, 200, 150, 250)
)
d_same <- scasim_fast(same_xy, duration ~ x + y | trial, 512, 384, 60, 1/30, modulator = 0)
stopifnot(abs(d_same["1", "2"] - 100) <= 1e-12)
d_same_ref <- scasim(same_xy, duration ~ x + y | trial, 512, 384, 60, 1/30, modulator = 0)
check_equal_mat(d_same, d_same_ref)

# 6. Single-trial edge case
one <- subset(eyemovements, trial == 1)
d_one <- scasim_fast(one, duration ~ x + y | trial, 512, 384, 60, 1/30)
stopifnot(
  identical(dim(d_one), c(1L, 1L)),
  identical(rownames(d_one), "1"),
  identical(colnames(d_one), "1"),
  d_one[1, 1] == 0
)

# 7. Empty data edge cases
empty_df <- eyemovements[0, ]
d_empty <- scasim_fast(empty_df, duration ~ x + y | trial, 512, 384, 60, 1/30)
stopifnot(identical(dim(d_empty), c(0L, 0L)))
d_empty_cross <- scasim_fast(empty_df, duration ~ x + y | trial, 512, 384, 60, 1/30,
                             data2 = one)
stopifnot(identical(dim(d_empty_cross), c(0L, 1L)))

# 8. Invalid normalize argument errors cleanly
err_caught <- tryCatch({
  scasim_fast(eyemovements, duration ~ x + y | trial, 512, 384, 60, 1/30,
              normalize = "invalid")
  FALSE
}, error = function(e) TRUE)
stopifnot(err_caught)
