# The standard renv bootstrap also works on a machine without renv installed.
sources <- .libPaths()
if (!requireNamespace("renv", quietly = TRUE)) source("renv/activate.R")
pins <- renv::lockfile_read("renv.lock")
versions <- vapply(pins$Packages, `[[`, "", "Version")
library_path <- renv::paths$library(project = getwd())
dir.create(library_path, recursive = TRUE, showWarnings = FALSE)

# Seed missing packages from matching local CRAN builds before requesting any
# downloads. Copies keep the restored library independent of later global updates.
available <- installed.packages(lib.loc = sources, fields = "Repository")
for (package in names(versions)) {
  matches <- available[, "Package"] == package & available[, "Version"] == versions[package] &
    available[, "Repository"] %in% "CRAN"
  if (!dir.exists(file.path(library_path, package)) && any(matches)) {
    origin <- available[which(matches)[1L], "LibPath"]
    stopifnot(file.copy(file.path(origin, package), library_path, recursive = TRUE))
  }
}

renv::restore(library = library_path, prompt = FALSE)
installed <- installed.packages(lib.loc = library_path, noCache = TRUE)
stopifnot(all(names(versions) %in% rownames(installed)),
          all(installed[names(versions), "Version"] == versions))
message("Verified ", length(versions), " locked R package versions.")
