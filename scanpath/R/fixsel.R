pcre <- function(pattern, text, subpattern) {
  x <- gregexpr(pattern, text, perl=TRUE, useBytes=FALSE)
  if (subpattern==0) {
    x
  } else {
    lapply(x, function(i) {
      r <- as.vector(attr(i, "capture.start")[,subpattern])
      attr(r, "match.length") <- as.vector(attr(i, "capture.length")[,subpattern])
      r
    })
  }
}

#' Finds fixations embedded in a context that is specified using a
#' regular expression.
#'
#' @title Find specific fixations
#' @param l a vector of single letters or single-digit integers each
#'   representing a fixation on a region of interest.
#' @param groups a grouping variable indicating to which scanpath each
#'   fixation belongs.  The search for matching patterns in performed
#'   within each group separately and matches crossing group boundaries
#'   are not considered.
#' @param expr a regular expression describing the scanpath pattern of
#'   interest.
#' @param nth specifies which match should be returned when there are
#'   multiple within a group.  The default is to return all matches.
#' @param subpattern the subpattern of interest.  If zero, the
#'   beginnings of the full patterns will be returned.  If n>0, the
#'   beginnings of the n-th subpatterns will be returned.
#' @return A vector giving the indices of the matches in l.
#' @export
#' @examples
#' data(eyemovements)
#' words <- eyemovements$word
#' trial <- eyemovements$trial
#'
#' # Find fixations on word 6 (which is represented by letter "f"):
#' idx <- find.fixation(words, trial, "6")
#' eyemovements[idx,]
#'
#' # Same, but use letters as region identifiers, which is necessary
#' # when there are more than 10 regions.  (Code assumes that regions
#' # are numbered in ascending order starting from 1.)
#' w <- letters[match(words, 1:26)]
#' idx <- find.fixation(w, trial, "f")
#' eyemovements[idx,]
#'
#' # Find fixations on word 6 but only the second match within
#' # a group (i.e., trial):
#' idx <- find.fixation(words, trial, "6", nth=2)
#' eyemovements[idx,]
#'
#' # Find fixations on word 6 that are followed by fixations on word 7:
#' idx <- find.fixation(words, trial, "67")
#' eyemovements[idx,]
#'
#' # Find those fixations on word 6 that are preceded by fixations on
#' # word 5:
#' idx <- find.fixation(words, trial, "5(6)", subpattern=1)
#' eyemovements[idx,]
#'
#' # Find the beginning of a second sweep over the sentence:
#' idx <- find.fixation(words, trial, "[123]+[456]+[78]+([123]+[456]+[78]+)", subpattern=1)
#' eyemovements[idx,]
find.fixation <- function(l, groups, expr, nth=NA, subpattern=0) {
  
  l <- as.character(l)
  if (!all(nchar(l)==1)) {
    stop("Some region identifiers have more (or less) digits than one: ",
         paste(unique(l)[nchar(unique(l))!=1], collapse=", "))
  }

  stopifnot(length(nth)==1,
            (is.na(nth) && !is.nan(nth)) ||
              (is.numeric(nth) && is.finite(nth) && nth>0 && floor(nth)==nth))

  group_lengths <- if (is.list(groups)) lengths(groups) else length(groups)
  if (!length(group_lengths) || any(group_lengths != length(l))) {
    stop("groups must provide one group per fixation")
  }
  group_rows <- split(seq_along(l), groups, drop=TRUE)
  scanpaths <- vapply(group_rows, function(i) paste(l[i], collapse=""), character(1))

  matches <- pcre(expr, scanpaths, subpattern)
  res <- unlist(Map(function(rows, m) {
    starts <- as.integer(m)
    lens <- attr(m, "match.length")
    if (!is.na(nth)) {
      starts <- starts[nth]
      lens <- lens[nth]
    }
    valid <- !is.na(starts) & starts > 0L & !is.na(lens) & lens > 0L
    rows[starts[valid]]
  }, group_rows, matches), use.names=FALSE)

  if (is.null(res)) integer(0) else res

}

#' Identifies sequences of fixations that match a pattern specified
#' using a regular expression.
#'
#' @title Identify scanpath patterns
#' @param l a vector of single letters or single-digit integers each
#'   representing a fixation on a region of interest.
#' @param groups a grouping variable indicating to which scanpath each
#'   fixation belongs.  The search for matching patterns in performed
#'   within each group separately and matches crossing group
#'   boundaries are not considered.
#' @param expr a regular expression describing the scanpath pattern of
#'   interest.
#' @param subpattern the subpattern of interest.  If zero, the
#'   complete match will be marked.  If n>0, only the n-th subpattern
#'   will be marked.  See examples.
#' @param nth a positive integer selecting which match to mark within
#'   each scanpath.  The default is to mark the first match.  Scanpaths
#'   with fewer than \code{nth} matches, an empty match, or an unmatched
#'   capture at that position are skipped.
#' @return A vector giving the indices of the matching fixations.
#' @export
#' @examples
#' data(eyemovements)
#' words <- eyemovements$word
#' trial <- eyemovements$trial
#'
#' # Scanpaths from the last word until the end of the trial:
#' idx <- match.scanpath(words, trial, "8.+")
#' scanpaths <- eyemovements[idx,]
#' plot_scanpaths(scanpaths, duration~x|trial)
#'
#' # Same, but use letters as region identifiers, which is necessary
#' # when there are more than 10 regions.  (Code assumes that regions
#' # are numbered in ascending order starting from 1.)
#' w <- letters[match(words, 1:26)]
#' idx <- match.scanpath(w, trial, "h.+")
#' scanpaths <- eyemovements[idx,]
#' plot_scanpaths(scanpaths, duration~x|trial)
#'
#' # Scanpaths from third word until a fixation on the second word:
#' idx <- match.scanpath(words, trial, "3.+2")
#' scanpaths <- eyemovements[idx,]
#' plot_scanpaths(scanpaths, duration~x|trial)
#'
#' # Find scanpaths from the third word until the end of the trial but
#' # only if they contain a fixation on the second word:
#' idx <- match.scanpath(words, trial, "3.+2.*")
#' scanpaths <- eyemovements[idx,]
#' plot_scanpaths(scanpaths, duration~x|trial)
#'
#' # Find scanpaths spanning words 6, 7, and 8 but only those that
#' # are directly preceded by a fixation on word 4:
#' idx <- match.scanpath(words, trial, "4([678]+)", subpattern=1)
#' scanpaths <- eyemovements[idx,]
#' plot_scanpaths(scanpaths, duration~word|trial)
match.scanpath <- function(l, groups, expr, subpattern=0, nth=1) {

  l <- as.character(l)
  if (!all(nchar(l)==1)) {
    stop("Some region identifiers have more (or less) digits than one: ",
         paste(unique(l)[nchar(unique(l))!=1], collapse=", "))
  }
  stopifnot(is.numeric(nth), length(nth)==1, is.finite(nth),
            nth>0, floor(nth)==nth)

  group_lengths <- if (is.list(groups)) lengths(groups) else length(groups)
  if (!length(group_lengths) || any(group_lengths != length(l))) {
    stop("groups must provide one group per fixation")
  }
  group_rows <- split(seq_along(l), groups, drop=TRUE)
  scanpaths <- vapply(group_rows, function(i) paste(l[i], collapse=""), character(1))

  matches <- pcre(expr, scanpaths, subpattern)
  starts <- vapply(matches, function(x) x[nth], integer(1))
  match_lengths <- vapply(matches, function(x) attr(x, "match.length")[nth], integer(1))
  matched <- which(starts > 0 & match_lengths > 0)

  if (!length(matched)) {
    warning("No fixations match the specified pattern.")
    return(integer(0))
  }

  unlist(lapply(matched, function(i) {
    group_rows[[i]][seq.int(from=starts[i], length.out=match_lengths[i])]
  }), use.names=FALSE)

}

