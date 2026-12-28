# swirl_tracker.R - which swirl lessons are done, in progress, or still to do
#
#   source("swirl_tracker.R")
#   swirl_tracker()          # every user
#   swirl_tracker("Sam")     # one user
# Put the source() line in your project's .Rprofile and the tracker also
# prints when R starts in the project and each time you leave swirl.
# At those times it also commits newly completed lessons and pushes to origin.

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

  # Commit newly completed lessons and push them to origin
  sync <- function() {
    data <- swirl_tracker_dirs()$data
    git <- function(...) {
      out <- suppressWarnings(system2("git",
        c("-C", shQuote(dirname(data)), ...),
        stdout = TRUE, stderr = TRUE, env = "GIT_TERMINAL_PROMPT=0"))
      if (!is.null(attr(out, "status"))) stop(paste(out, collapse = "\n"))
      out
    }
    folder <- shQuote(basename(data))
    changed <- git("status", "--porcelain", "--untracked-files=all",
                   "--", folder)
    done <- grep("^(\\?\\?|A | M|M ).*[.]done\"?$", changed, value = TRUE)
    if (!length(done)) return(invisible())
    # File names are Course_Lesson.rda.done, so use the installed course
    # folders to tell where the course name ends
    stems <- sub("[.]rda[.]done\"?$", "", basename(done))
    courses <- list.dirs(swirl_tracker_dirs()$courses, full.names = FALSE,
                         recursive = FALSE)
    course <- vapply(stems, function(x) {
      hit <- courses[startsWith(tolower(x), paste0(tolower(courses), "_"))]
      if (length(hit)) hit[which.max(nchar(hit))] else ""
    }, "")
    lesson <- ifelse(nzchar(course), substring(stems, nchar(course) + 2), stems)
    groups <- split(gsub("_", " ", lesson), gsub("_", " ", course))
    lessons <- paste(ifelse(nzchar(names(groups)), paste0(names(groups), ": "), ""),
                     vapply(groups, paste, "", collapse = ", "),
                     sep = "", collapse = "; ")
    git("add", "-A", "--", folder)
    git("commit", "-m", shQuote(paste("Complete swirl lesson -", lessons)),
        "--", folder)
    cat("\nCommitted:", lessons, "\n")
    git("push")
    cat("Pushed to origin.\n")
  }

  # Show the tracker without stopping R if something goes wrong
  show <- function() {
    tryCatch(swirl_tracker(),
             error = function(e) cat("Tracker:", conditionMessage(e), "\n"))
    if (interactive())
      tryCatch(sync(),
               error = function(e) cat("Git sync failed:", conditionMessage(e), "\n"))
  }

  # swirl runs as a task callback named "mini". Once it appears, add a second
  # callback that runs after it and notices when it has gone.
  watch_exit <- function(...) {
    if ("mini" %in% getTaskCallbackNames()) return(TRUE)
    show()
    FALSE
  }
  watch_start <- function(...) {
    running <- getTaskCallbackNames()
    if ("mini" %in% running && !"swirl_tracker_exit" %in% running)
      addTaskCallback(watch_exit, name = "swirl_tracker_exit")
    TRUE
  }
  for (name in c("swirl_tracker", "swirl_tracker_exit"))
    if (name %in% getTaskCallbackNames()) removeTaskCallback(name)
  addTaskCallback(watch_start, name = "swirl_tracker")

  if (interactive()) show()   # when the console opens
})
