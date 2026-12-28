# swirl_tracker.R - which swirl lessons are done, in progress, or still to do
#
#   source("swirl_tracker.R")
#   swirl_tracker()          # every user
#   swirl_tracker("Sam")     # one user
# Put the source() line in your project's .Rprofile and the tracker also
# prints by itself once a lesson has been completed.

local({
  swirl_tracker_dirs <- function() {
    from <- function(option, folder) {
      x <- getOption(option)
      if (is.null(x)) file.path(find.package("swirl"), folder) else x
    }
    list(data = from("swirl_data_dir", "user_data"),
         courses = from("swirl_courses_dir", "Courses"))
  }

  swirl_lessons <- function(course_dir) {
    manifest <- file.path(course_dir, "MANIFEST")    # gives the course's order
    lessons <- if (file.exists(manifest)) trimws(readLines(manifest, warn = FALSE))
               else list.dirs(course_dir, full.names = FALSE, recursive = FALSE)
    lessons[nzchar(lessons) & dir.exists(file.path(course_dir, lessons))]
  }

  swirl_tracker <- function(user = NULL) {
    dirs <- swirl_tracker_dirs()
    users <- if (is.null(user))
      list.dirs(dirs$data, full.names = FALSE, recursive = FALSE) else user
    courses <- list.dirs(dirs$courses, full.names = FALSE, recursive = FALSE)
    if (!length(users)) cat("No swirl users yet.\n")
    if (!length(courses)) cat("No courses installed.\n")

    key <- function(x) tolower(gsub(" ", "_", x))
    for (u in users) {
      files <- key(list.files(file.path(dirs$data, u)))
      for (course in courses) {
        lessons <- swirl_lessons(file.path(dirs$courses, course))
        if (!length(lessons)) next
        saved <- key(paste0(course, "_", lessons, ".rda"))
        done <- paste0(saved, ".done") %in% files
        started <- saved %in% files & !done
        cat("\n", u, " - ", gsub("_", " ", course), ": ", sum(done), " of ",
            length(lessons), " done\n", sep = "")
        mark <- ifelse(done, "[x]", ifelse(started, "[~]", "[ ]"))
        cat(paste0("  ", mark, " ", gsub("_", " ", lessons), "\n"), sep = "")
      }
    }
    if (length(users) && length(courses))
      cat("\n[x] done   [~] in progress   [ ] to do\n")
    invisible()
  }

  # Make swirl_tracker() available without adding anything to your workspace,
  # so swirl doesn't see it and rm(list = ls()) doesn't remove it
  if ("swirl_tools" %in% search()) detach("swirl_tools", character.only = TRUE)
  attach(list(swirl_tracker = swirl_tracker), name = "swirl_tools")

  # Automatic update: after each command, look for newly completed lessons
    completed <- function() {
      f <- list.files(swirl_tracker_dirs()$data, pattern = "[.]done$",
                      recursive = TRUE, full.names = TRUE)
      paste(f, file.mtime(f))
    }
    seen <- tryCatch(completed(), error = function(e) character())
    if ("swirl_tracker" %in% getTaskCallbackNames())
      removeTaskCallback("swirl_tracker")
    addTaskCallback(function(...) {
      tryCatch({
        now <- completed()
        if (length(setdiff(now, seen))) swirl_tracker()
        seen <<- now
      }, error = function(e) NULL)
      TRUE
    }, name = "swirl_tracker")
})
