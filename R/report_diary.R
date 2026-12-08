# Each row contains one worker's counts for one observed shift type.
# Rows have no identifier linking workers across shifts or to sensor records.
read_shift_diary <- function(path = "data/shift_diary.csv", roster = NULL) {
  x <- utils::read.csv(path, stringsAsFactors = FALSE, colClasses = c("character", rep("integer", 5L)))
  stopifnot(identical(names(x), c("shift", "sunlight_more", "sunlight_less", "sunlight_equal",
                                "sleep_yes", "sleep_no")),
            !anyNA(x), all(as.matrix(x[-1L]) >= 0L))
  codes <- c(Early = "A", Late = "B", Night = "C")
  stopifnot(setequal(x$shift, names(codes)))
  x$n <- x$sleep_yes + x$sleep_no
  stopifnot(all(x$n > 0L), all(x$n == x$sunlight_more + x$sunlight_less + x$sunlight_equal))
  if (!is.null(roster)) {
    # Check the distribution of duty counts within each shift with no person linkage.
    scheduled <- table(roster$participant, factor(roster$code, levels = codes))
    for (shift in names(codes)) {
      expected <- as.integer(scheduled[, codes[[shift]]])
      stopifnot(identical(sort(x$n[x$shift == shift]), sort(expected[expected > 0L])))
    }
  }
  x <- aggregate(x[-1L], list(shift = x$shift), sum)
  x <- x[match(names(codes), x$shift), ]
  x$code <- unname(codes[x$shift])
  x[c("shift", "code", "n", "sunlight_more", "sunlight_less", "sunlight_equal", "sleep_yes", "sleep_no")]
}
