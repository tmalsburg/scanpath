library(scanpath)

trial_paths <- c("abxabbb", "abx", "ababb")
trials <- rep(seq_along(trial_paths), nchar(trial_paths))
regions <- unlist(strsplit(trial_paths, ""))

stopifnot(
  identical(match.scanpath(regions, trials, "ab+"), c(1L, 2L, 8L, 9L, 11L, 12L)),
  identical(match.scanpath(regions, trials, "a(b+)", 1), c(2L, 9L, 12L)),
  identical(match.scanpath(regions, trials, "ab+", nth = 2), c(4L:7L, 13L:15L)),
  identical(match.scanpath(regions, trials, "a(b+)", 1, nth = 2), c(5L:7L, 14L:15L))
)

interleaved <- rep(c("a", "b", "a", "b"), each = 2)
trial_ids <- rep(c("z", "x"), 4)
trial_factor <- factor(trial_ids, levels = c("z", "unused", "x"))
stopifnot(
  identical(match.scanpath(interleaved, trial_ids, "ab", nth = 2), c(6L, 8L, 5L, 7L)),
  identical(match.scanpath(interleaved, trial_factor, "ab"), c(1L, 3L, 2L, 4L)),
  identical(match.scanpath(interleaved, trial_factor, "ab", nth = 2), c(5L, 7L, 6L, 8L))
)

regions <- strsplit("abxaaxab", "")[[1]]
trials <- rep(1:2, each = 4)
stopifnot(identical(
  match.scanpath(regions, trials, "a(b)?", subpattern = 1, nth = 2),
  8L
))

for (pattern in c("ab", "(?=a)")) {
  warned <- FALSE
  missing_match <- withCallingHandlers(
    match.scanpath(regions, trials, pattern, nth = 2),
    warning = function(w) {
      warned <<- TRUE
      stopifnot(conditionMessage(w) == "No fixations match the specified pattern.")
      invokeRestart("muffleWarning")
    }
  )
  stopifnot(warned, identical(missing_match, integer(0)))
}
