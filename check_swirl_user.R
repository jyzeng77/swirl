# check_swirl_user.R - show what swirl has stored for a user (read-only)
#
# In R / RStudio:
#   source("check_swirl_user.R")
#   check_swirl_user()           # list users
#   check_swirl_user("Sam")      # show one user's data
# From a terminal:
#   Rscript check_swirl_user.R Sam

swirl_user_data_dir <- function() {
  dir <- getOption("swirl_data_dir")          # custom location, if set
  if (!is.null(dir)) return(dir)
  file.path(find.package("swirl"), "user_data")  # swirl's default
}

show_progress_file <- function(path) {
  done <- grepl("[.]done$", path)
  cat("\n---", basename(path), if (done) "(completed)" else "(in progress)", "---\n")
  cat("Last saved:", format(file.mtime(path)), "\n")

  e <- tryCatch(readRDS(path), error = function(err) err)
  if (inherits(e, "error")) {
    cat("Could not read file:", conditionMessage(e), "\n")
    return(invisible())
  }
  field <- function(name) get0(name, envir = e, inherits = FALSE)

  les <- field("les")
  if (!is.null(les)) {
    cat("Course:", attr(les, "course_name"), "\n")
    cat("Lesson:", attr(les, "lesson_name"), "\n")
    row <- field("row")
    if (!done && !is.null(row)) cat("Position: step", row, "of", nrow(les), "\n")
  }
  if (!is.null(field("skips"))) cat("Questions skipped:", field("skips"), "\n")

  vars <- as.list(field("snapshot"))
  if (length(vars) > 0) {
    cat("Saved workspace variables:\n")
    for (name in names(vars)) {
      cat("  ", name, ":", sep = "")
      str(vars[[name]], give.attr = FALSE, vec.len = 3)
    }
  }
}

check_swirl_user <- function(user = NULL, data_dir = swirl_user_data_dir()) {
  users <- list.dirs(data_dir, full.names = FALSE, recursive = FALSE)

  if (is.null(user)) {
    if (length(users) == 0) cat("No swirl users found in", data_dir, "\n")
    else cat("Users in ", data_dir, ":\n", paste0("  ", users, "\n"), sep = "")
    return(invisible(users))
  }
  if (!user %in% users) {
    cat("No user '", user, "'. Available: ", paste(users, collapse = ", "), "\n", sep = "")
    return(invisible(NULL))
  }

  udir  <- file.path(data_dir, user)
  files <- list.files(udir, full.names = TRUE)
  cat("User:", user, "\nFolder:", udir, "\n")
  if (length(files) == 0) cat("No stored data yet.\n")

  progress <- grep("[.]rda([.]done)?$", files, value = TRUE)
  for (f in progress) show_progress_file(f)

  # Logs exist only if swirl_options(swirl_logging = TRUE) was set
  for (f in grep("[.]swlog$", files, value = TRUE)) {
    cat("\n--- Log:", basename(f), "---\n")
    str(readRDS(f))
  }

  # Coursera credential files: course ID, email, password
  for (f in grep("[.]txt$", files, value = TRUE)) {
    cat("\n--- Coursera submission file:", basename(f), "---\n")
    x <- readLines(f, warn = FALSE)
    cat("Course ID:", x[1], "\nEmail:", x[2], "\nPassword: (hidden)\n")
  }

  invisible(files)
}

if (sys.nframe() == 0 && !interactive()) {
  args <- commandArgs(trailingOnly = TRUE)
  check_swirl_user(if (length(args) > 0) args[1])
}
