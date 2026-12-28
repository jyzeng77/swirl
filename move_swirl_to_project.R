# move_swirl_to_project.R - one-time move of swirl data into this project.
# Close any running lesson first, then from the project folder run:
#   source("move_swirl_to_project.R")
# It copies (never deletes) the originals, and is safe to run again.

local({
  project <- normalizePath(getwd())
  if (length(list.files(project, pattern = "[.]Rproj$")) == 0)
    stop("Run this from your project folder (the one with the .Rproj file).")

  pkg <- find.package("swirl")
  old <- list(data = file.path(pkg, "user_data"), courses = file.path(pkg, "Courses"))
  new <- list(data = file.path(project, "user_data"), courses = file.path(project, "Courses"))

  # 1. Copy, without overwriting anything already in the project
  for (kind in names(old)) {
    dir.create(new[[kind]], showWarnings = FALSE)
    items <- list.files(old[[kind]], all.files = TRUE, recursive = TRUE)
    for (item in items) {
      to <- file.path(new[[kind]], item)
      dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
      if (!file.exists(to) &&
          !file.copy(file.path(old[[kind]], item), to, copy.date = TRUE))
        stop("Could not copy ", item)
    }
  }

  # 2. Repoint the paths stored inside each saved lesson
  saved <- list.files(new$data, pattern = "[.]rda([.]done)?$",
                      recursive = TRUE, full.names = TRUE)
  for (f in saved) {
    e <- readRDS(f)
    when <- file.mtime(f)
    e$udat <- dirname(f)
    e$progress <- file.path(dirname(f), sub("[.]done$", "", basename(f)))
    if (!is.null(e$path))
      e$path <- sub(old$courses, new$courses, e$path, fixed = TRUE)
    saveRDS(e, f)
    Sys.setFileTime(f, when)
  }

  # 3. Make swirl use the project folders from now on
  add_lines <- function(file, lines) {
    have <- if (file.exists(file)) readLines(file, warn = FALSE) else character()
    missing <- setdiff(lines, have)
    if (length(missing)) writeLines(c(have, missing), file)
  }
  settings <- sprintf('options(swirl_%s_dir = "%s")',
                      c("data", "courses"), c(new$data, new$courses))
  add_lines(".Rprofile", settings)
  add_lines(".gitignore", c("user_data/**/*.txt", "Courses/"))
  options(swirl_data_dir = new$data, swirl_courses_dir = new$courses)

  cat("Done.", length(saved), "saved lesson file(s) now point to", new$data, "\n")
})
