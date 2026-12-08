# Each row codes one post-study summary. Missing denotes an item for which
# the source contains no explicit response.
read_wear_experience <- function(path = "data/wear_experience.csv") {
  x <- utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character")
  items <- c("Discomfort", "Changed sleep behavior", "Changed general behavior")
  answers <- c("Yes", "No", "Missing")
  stopifnot(identical(names(x), c("discomfort", "sleep_changed", "behavior_changed")),
            nrow(x) > 0L, all(as.matrix(x) %in% answers))
  counts <- vapply(x, function(column) tabulate(match(column, answers), length(answers)),
                   integer(length(answers)))
  data.frame(item = rep(items, times = length(answers)), answer = rep(answers, each = length(items)),
             workers = as.integer(t(counts)), total = nrow(x))
}

analyse_feasibility <- function(light, rest, diary, path = "data/wear_experience.csv") {
  experience <- read_wear_experience(path)
  shifts <- levels(droplevels(light$shifts$shift))
  scheduled <- as.integer(table(factor(light$shifts$shift, shifts)))
  light_duties <- as.integer(table(factor(light$shifts$shift[light$shifts$complete], shifts)))
  rest_duties <- as.integer(table(factor(rest$on_duty$shift[rest$on_duty$eligible], shifts)))
  diary_duties <- diary$n[match(shifts, diary$shift)]
  stopifnot(all(experience$total == length(unique(light$roster$participant))),
            all(diary_duties == scheduled), all(rest_duties <= light_duties))
  yield <- data.frame(shift = shifts, scheduled, diary_duties, light_duties, rest_duties)
  list(experience = experience, yield = yield)
}

# One cross-referenceable Quarto table with two native subtables. Write the
# returned Markdown from a cell with output: asis (cat(feasibility_table(x))).
feasibility_table <- function(feasibility) {
  experience <- feasibility$experience
  values <- xtabs(workers ~ item + answer, experience)
  values <- values[c("Discomfort", "Changed sleep behavior", "Changed general behavior"),
                   c("Yes", "No", "Missing"), drop = FALSE]
  workers <- data.frame(Measure = rownames(values), unclass(values), row.names = NULL)

  y <- feasibility$yield
  available <- t(as.matrix(y[c("diary_duties", "light_duties", "rest_duties")]))
  fractions <- lapply(seq_len(nrow(y)), function(i) paste0(available[, i], "/", y$scheduled[i]))
  names(fractions) <- y$shift
  duties <- data.frame(Measure = c("Diary items represented", "Complete light record",
                                    "Complete rest scoring"), fractions, row.names = NULL)
  markdown <- function(x) as.character(knitr::kable(x, format = "pipe", align = c("l", "c", "c", "c")))
  paste(c("::: {#tbl-feasibility layout-ncol=1}", "", markdown(workers), "",
          sprintf(": Post-study reports from %d workers {#tbl-experience}", unique(experience$total)),
          "", markdown(duties), "", ": Data available per rostered duty {#tbl-duty-yield}", "",
          "Feasibility of wrist monitoring during rotating shifts. Missing indicates the absence of an",
          "explicit post-study response. Fractions use all rostered duties of each type. Diary",
          "items covered sleep on duty and perceived sunlight. Complete light and rest records",
          "required 480 light minutes and 48 ten-minute rest scores, respectively.", ":::", ""),
        collapse = "\n")
}
