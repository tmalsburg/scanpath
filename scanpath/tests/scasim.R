library(scanpath)

rscasim_matrix <- function(data, formula, cx, cy, dist, us, modulator = 0.83,
                           data2 = NULL, formula2 = formula, normalize = FALSE) {
  tr1 <- as.character(formula[[3]][[3]])
  s1 <- split(data, data[[tr1]], drop = TRUE)
  if (is.null(data2)) {
    n <- length(s1)
    m <- matrix(0, nrow = n, ncol = n, dimnames = list(names(s1), names(s1)))
    if (n > 1L) {
      for (i in seq_len(n - 1L)) {
        for (j in (i + 1L):n) {
          a <- rscasim(s1[[i]], s1[[j]], formula, cx, cy, dist, us, modulator)
          val <- sum(a$cost)
          if (identical(normalize, "durations")) {
            dur_col <- as.character(formula[[2]])
            val <- val / (sum(s1[[i]][[dur_col]]) + sum(s1[[j]][[dur_col]]))
          } else if (identical(normalize, "fixations")) {
            val <- val / (nrow(s1[[i]]) + nrow(s1[[j]]))
          }
          m[i, j] <- m[j, i] <- val
        }
      }
    }
    return(m)
  }

  tr2 <- as.character(formula2[[3]][[3]])
  s2 <- split(data2, data2[[tr2]], drop = TRUE)
  # Rename data2 columns to match formula for rscasim
  dur1 <- as.character(formula[[2]])
  x1 <- as.character(formula[[3]][[2]][[2]])
  y1 <- as.character(formula[[3]][[2]][[3]])
  dur2 <- as.character(formula2[[2]])
  x2 <- as.character(formula2[[3]][[2]][[2]])
  y2 <- as.character(formula2[[3]][[2]][[3]])

  m <- matrix(0, nrow = length(s1), ncol = length(s2),
              dimnames = list(names(s1), names(s2)))
  for (i in seq_along(s1)) {
    for (j in seq_along(s2)) {
      t_df <- data.frame(
        setNames(list(s2[[j]][[dur2]], s2[[j]][[x2]], s2[[j]][[y2]], s2[[j]][[tr2]]),
                 c(dur1, x1, y1, tr1))
      )
      a <- rscasim(s1[[i]], t_df, formula, cx, cy, dist, us, modulator)
      val <- sum(a$cost)
      if (identical(normalize, "durations")) {
        val <- val / (sum(s1[[i]][[dur1]]) + sum(t_df[[dur1]]))
      } else if (identical(normalize, "fixations")) {
        val <- val / (nrow(s1[[i]]) + nrow(t_df))
      }
      m[i, j] <- val
    }
  }
  m
}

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

# 1. Agreement with pure-R rscasim() across modulators and normalizations
for (mod in c(0, 0.5, 0.83, 1)) {
  for (norm in list(FALSE, "durations", "fixations")) {
    d_ref <- rscasim_matrix(eyemovements, duration ~ x + y | trial,
                            512, 384, 60, 1/30, modulator = mod, normalize = norm)
    d_c   <- scasim(eyemovements, duration ~ x + y | trial,
                    512, 384, 60, 1/30, modulator = mod, normalize = norm)
    check_equal_mat(d_c, d_ref)
    stopifnot(all(diag(d_c) == 0), isSymmetric(d_c))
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
    d_ref <- rscasim_matrix(s1, duration ~ x + y | trial, 512, 384, 60, 1/30,
                            modulator = mod, data2 = s2_renamed,
                            formula2 = dur ~ px + py | tr, normalize = norm)
    d_c   <- scasim(s1, duration ~ x + y | trial, 512, 384, 60, 1/30,
                    modulator = mod, data2 = s2_renamed,
                    formula2 = dur ~ px + py | tr, normalize = norm)
    check_equal_mat(d_c, d_ref)
    stopifnot(d_c["3", "3"] == 0)
  }
}

# 3. Non-contiguous/interleaved rows, unsorted character IDs, unused factor levels,
#    and fixations directly at projection center (512, 384)
set.seed(42)
lens <- c(1, 2, 5, 1, 8, 4)
trial_names <- c("t10", "t2", "t1", "t12", "t3", "t11")
rows <- do.call(rbind, Map(function(nm, k) {
  data.frame(
    trial = rep(nm, k),
    x = sample(c(100, 512, 900), k, replace = TRUE),
    y = sample(c(100, 384, 600), k, replace = TRUE),
    duration = sample(50:400, k, replace = TRUE),
    stringsAsFactors = FALSE
  )
}, trial_names, lens))

interleave_idx <- order(ave(seq_len(nrow(rows)), rows$trial, FUN = seq_along))
rows_interleaved <- rows[interleave_idx, ]

d_ref_char <- rscasim_matrix(rows_interleaved, duration ~ x + y | trial, 512, 384, 60, 1/30)
d_c_char   <- scasim(rows_interleaved, duration ~ x + y | trial, 512, 384, 60, 1/30)
check_equal_mat(d_c_char, d_ref_char)

rows_factor <- rows_interleaved
rows_factor$trial <- factor(rows_factor$trial,
                            levels = c("unused_a", rev(trial_names), "unused_b"))
d_ref_fac <- rscasim_matrix(rows_factor, duration ~ x + y | trial, 512, 384, 60, 1/30)
d_c_fac   <- scasim(rows_factor, duration ~ x + y | trial, 512, 384, 60, 1/30)
check_equal_mat(d_c_fac, d_ref_fac)

# 4. inverse.gnomonic at projection center returns (0, 0), not NaN
ig <- inverse.gnomonic(c(512, 600), c(384, 384), 512, 384, 60, 1/30)
stopifnot(
  identical(ig$lat[1], 0),
  identical(ig$lon[1], 0),
  all(is.finite(ig$lat)),
  all(is.finite(ig$lon))
)

# 5. Identical coordinates with different durations (tests acos clamping / exact angle 0)
same_xy <- data.frame(
  trial = c(1, 1, 2, 2),
  x = c(330, 492, 330, 492),
  y = c(381, 382, 381, 382),
  duration = c(100, 200, 150, 250)
)
d_same <- scasim(same_xy, duration ~ x + y | trial, 512, 384, 60, 1/30, modulator = 0)
stopifnot(abs(d_same["1", "2"] - 100) <= 1e-12)

# 6. Single-trial edge case
one <- subset(eyemovements, trial == 1)
d_one <- scasim(one, duration ~ x + y | trial, 512, 384, 60, 1/30)
stopifnot(
  identical(dim(d_one), c(1L, 1L)),
  identical(rownames(d_one), "1"),
  identical(colnames(d_one), "1"),
  d_one[1, 1] == 0
)

# 7. Empty data edge cases
empty_df <- eyemovements[0, ]
d_empty <- scasim(empty_df, duration ~ x + y | trial, 512, 384, 60, 1/30)
stopifnot(identical(dim(d_empty), c(0L, 0L)))
d_empty_cross <- scasim(empty_df, duration ~ x + y | trial, 512, 384, 60, 1/30,
                        data2 = one)
stopifnot(identical(dim(d_empty_cross), c(0L, 1L)))

# 8. Invalid normalize argument errors cleanly
err_caught <- tryCatch({
  scasim(eyemovements, duration ~ x + y | trial, 512, 384, 60, 1/30,
         normalize = "invalid")
  FALSE
}, error = function(e) TRUE)
stopifnot(err_caught)

# 9. which.centroid accepts a dist object
d <- as.dist(scasim(eyemovements, duration ~ x + y | trial, 512, 384, 60, 1/30))
m <- as.matrix(d)
stopifnot(
  identical(which.centroid(d), which.centroid(m)),
  identical(which.centroid(d, c("1", "2", "3")),
            which.centroid(m, c("1", "2", "3")))
)
