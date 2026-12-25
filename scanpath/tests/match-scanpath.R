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

# find.fixation regression tests (unsorted/interleaved groups, unused levels, empty/optional captures)
ff_paths <- c("abxabbb", "abx", "ababb")
ff_trials <- rep(seq_along(ff_paths), nchar(ff_paths))
ff_regions <- unlist(strsplit(ff_paths, ""))
stopifnot(
  identical(find.fixation(ff_regions, ff_trials, "ab+"), c(1L, 4L, 8L, 11L, 13L)),
  identical(find.fixation(ff_regions, ff_trials, "ab+", nth = 2), c(4L, 13L)),
  identical(find.fixation(ff_regions, ff_trials, "a(b+)", subpattern = 1), c(2L, 5L, 9L, 12L, 14L)),
  identical(find.fixation(ff_regions, ff_trials, "a(b+)", nth = 2, subpattern = 1), c(5L, 14L))
)

unsorted_trials <- c("t2", "t2", "t2", "t10", "t10")
unsorted_words <- c(1, 2, 3, 4, 5)
stopifnot(
  identical(find.fixation(unsorted_words, unsorted_trials, "3"), 3L),
  identical(find.fixation(unsorted_words, unsorted_trials, "4"), 4L)
)

stopifnot(
  identical(find.fixation(interleaved, trial_ids, "ab"), c(2L, 6L, 1L, 5L)),
  identical(find.fixation(interleaved, trial_ids, "ab", nth = 2), c(6L, 5L)),
  identical(find.fixation(interleaved, trial_factor, "ab"), c(1L, 5L, 2L, 6L)),
  identical(find.fixation(interleaved, trial_factor, "ab", nth = 2), c(5L, 6L)),
  identical(find.fixation(regions, trials, "a(b)?", subpattern = 1), c(2L, 8L)),
  identical(find.fixation(regions, trials, "a(b)?", nth = 2, subpattern = 1), 8L),
  identical(find.fixation(regions, trials, "z"), integer(0)),
  identical(find.fixation(regions, trials, "(?=a)"), integer(0))
)

# constant.vars with unused factor levels
df_cv <- data.frame(
  trial = factor(c("a", "a", "b", "b"), levels = c("a", "unused", "b")),
  subj = c("s1", "s1", "s2", "s2"),
  word = c(1, 2, 1, 2)
)
cv <- constant.vars(df_cv, trial)
stopifnot(
  identical(names(cv), c("trial", "subj")),
  identical(as.character(cv$trial), c("a", "b")),
  identical(cv$subj, c("s1", "s2"))
)

# plot_scanpaths() with unused trial factor levels (1d plot)
p <- plot_scanpaths(
  data.frame(trial = factor(c("a", "a"), levels = c("a", "unused")),
             word = c(1, 2), duration = c(100, 200)),
  duration ~ word | trial)
stopifnot(identical(as.character(unique(p$data$trial)), "a"))
