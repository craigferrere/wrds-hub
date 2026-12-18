# Work inside a research project while keeping every hub function.
# Only base R is used, so these work before connecting to WRDS.
#
#   projects                         list projects
#   join_project("corwin")           part of the name is enough
#   save_data(x, "ford_owners")      dated copy in data_raw, plus a note
#   ford <- load_data("ford_owners") newest copy
#   leave_project()

.projects_root <- function() {
  root <- getOption("wrds.projects", file.path(dirname(dirname(wrds_hub_path())), "research-projects"))
  if (!dir.exists(root)) stop("Projects folder not found: ", root, call. = FALSE)
  normalizePath(root)
}

.projects_names <- function() {
  found <- list.dirs(.projects_root(), recursive = FALSE, full.names = FALSE)
  sort(found[!grepl("^[._]", found)])
}

# Full name, case ignored, start of the name, then any part of it.
.projects_match <- function(name) {
  if (!is.character(name) || length(name) != 1L || is.na(name) || !nzchar(trimws(name))) {
    stop("Put one project name in quotes.", call. = FALSE)
  }
  all <- .projects_names()
  plain <- function(x) tolower(gsub("[ _-]+", "-", trimws(x)))
  for (test in list(function(x) all == x, function(x) plain(all) == plain(x),
                    function(x) startsWith(plain(all), plain(x)),
                    function(x) grepl(plain(x), plain(all), fixed = TRUE))) {
    hit <- all[test(name)]
    if (length(hit)) return(hit)
  }
  character()
}

.projects_choose <- function(options) {
  if (!.wrds_can_ask()) {
    stop("More than one project fits: ", paste(options, collapse = ", "), ".", call. = FALSE)
  }
  cat("\n", sprintf(" %2d  %s\n", seq_along(options), options), "\n", sep = "")
  repeat {
    answer <- .wrds_ask("Type a number, or 0 to cancel: ")
    if (answer %in% c("", "0")) return(NULL)
    if (grepl("^[0-9]{1,3}$", answer) && as.integer(answer) <= length(options)) {
      return(options[as.integer(answer)])
    }
    cat("Choose a number from 1 to ", length(options), ".\n", sep = "")
  }
}

join_project <- function(name = NULL) {
  if (is.null(name)) {
    hit <- .projects_names()
    if (!length(hit)) stop("No projects yet. Make one with new_project(\"name\").", call. = FALSE)
  } else {
    hit <- .projects_match(name)
    if (!length(hit)) stop("No project matches \"", name, "\". Type projects to see them.", call. = FALSE)
  }
  if (is.null(name) || length(hit) > 1L) {
    hit <- .projects_choose(hit)
    if (is.null(hit)) return(invisible(NULL))
  }
  session <- .GlobalEnv$.wrds_session
  path <- file.path(.projects_root(), hit)
  # Remember where the session was only the first time, so switching projects
  # and then leaving still returns there.
  if (is.null(session$project)) session$before <- list(folder = getwd(), prompt = getOption("prompt"))
  setwd(path)
  session$project <- path
  label <- if (nchar(hit) > 24L) paste0(substr(hit, 1L, 22L), "..") else hit
  options(prompt = paste0(label, "> "))
  saved <- nrow(.projects_files(path))
  cat("Joined ", hit, ". ", if (saved) paste0(saved, " saved data file", if (saved > 1L) "s", ". Type load_data() to list.")
      else "No saved data yet.", "\n", sep = "")
  if (file.exists(file.path(path, "renv", "activate.R"))) {
    cat("This project has its own R packages (renv). They are not switched on; you keep the hub's packages.\n")
  }
  invisible(path)
}

leave_project <- function() {
  session <- .GlobalEnv$.wrds_session
  if (is.null(session$project)) {
    cat("You are not in a project.\n")
    return(invisible(NULL))
  }
  name <- basename(session$project)
  if (dir.exists(session$before$folder)) setwd(session$before$folder)
  options(prompt = session$before$prompt)
  session$project <- NULL
  session$before <- NULL
  cat("Left ", name, ".\n", sep = "")
  invisible(NULL)
}

.projects_current <- function() {
  path <- .GlobalEnv$.wrds_session$project
  if (is.null(path)) stop("Join a project first: join_project(\"name\").", call. = FALSE)
  if (!dir.exists(path)) stop("The project folder is gone: ", path, call. = FALSE)
  path
}

new_project <- function(name) {
  if (!is.character(name) || length(name) != 1L || is.na(name)) {
    stop("Put one project name in quotes.", call. = FALSE)
  }
  tidy <- gsub("[ _]+", "-", tolower(trimws(name)))
  if (!grepl("^[a-z0-9][a-z0-9-]*$", tidy)) {
    stop("Use letters, numbers and hyphens in the name.", call. = FALSE)
  }
  path <- file.path(.projects_root(), tidy)
  if (tidy %in% tolower(.projects_names()) || file.exists(path)) {
    stop("\"", tidy, "\" already exists. Use join_project(\"", tidy, "\").", call. = FALSE)
  }
  for (folder in c("data_raw", "data_clean", "scripts", "outputs/figures", "outputs/tables")) {
    dir.create(file.path(path, folder), recursive = TRUE)
  }
  writeLines(c(paste("#", tidy), "", paste("Started", format(Sys.Date()))), file.path(path, "README.md"))
  writeLines(c("Version: 1.0", "", "RestoreWorkspace: No", "SaveWorkspace: No", "Encoding: UTF-8"),
             file.path(path, paste0(tidy, ".Rproj")))
  hub <- if (dirname(.projects_root()) == dirname(dirname(wrds_hub_path()))) {
    paste0("../../", basename(dirname(wrds_hub_path())), "/", basename(wrds_hub_path()), "/R/startup.R")
  } else file.path(wrds_hub_path(), "R", "startup.R")
  writeLines(c("# Run from the project folder.",
    paste0("if (!exists(\"join_project\")) source(\"", hub, "\")"),
    paste0("join_project(\"", tidy, "\")"), "con <- wrds_start(reference = FALSE)", ""),
    file.path(path, "scripts", "01_get_data.R"))
  cat("Made ", tidy, ".\n", sep = "")
  join_project(tidy)
}

.projects_data_name <- function(name) {
  if (!is.character(name) || length(name) != 1L || is.na(name) || !grepl("^[A-Za-z0-9][A-Za-z0-9_-]*$", name)) {
    stop("Use a short name with letters, numbers, _ or -, such as \"ford_owners\".", call. = FALSE)
  }
  name
}

# Dated copies, and older files saved as plain name.rds (date and copy are NA).
.projects_files <- function(path) {
  empty <- data.frame(name = character(), folder = character(), date = as.Date(character()),
                      copy = integer(), file = character())
  rows <- lapply(c("data_raw", "data_clean"), function(folder) {
    files <- list.files(file.path(path, folder), pattern = "\\.rds$", ignore.case = TRUE)
    if (!length(files)) return(empty)
    stem <- sub("\\.rds$", "", files, ignore.case = TRUE)
    parts <- regmatches(stem, regexec("^(.+)_([0-9]{4}-[0-9]{2}-[0-9]{2})(_([0-9]+))?$", stem))
    dated <- lengths(parts) > 0L
    pick <- function(i) vapply(parts, function(p) if (length(p)) p[i] else NA_character_, character(1))
    copy <- as.integer(pick(5L))
    copy[dated & is.na(copy)] <- 1L
    data.frame(name = ifelse(dated, pick(2L), stem), folder = folder,
               date = as.Date(pick(3L), optional = TRUE), copy = copy,
               file = file.path(path, folder, files))
  })
  do.call(rbind, c(list(empty), rows))
}

# The code that made an object, from the console history when available.
.projects_history <- function() {
  file <- tempfile()
  on.exit(unlink(file))
  tryCatch({
    utils::savehistory(file)
    readLines(file, warn = FALSE)
  }, error = function(e) character())
}

.projects_code <- function(expression) {
  if (!is.symbol(expression)) return(deparse(expression))
  name <- as.character(expression)
  lines <- .projects_history()
  assign <- paste0("^\\s*\\Q", name, "\\E\\s*(<-|=(?!=))")
  at <- utils::tail(grep(assign, lines, perl = TRUE), 1L)
  if (!length(at)) return(paste0(name, "  (the code that made it was not in the console history)"))
  # A command may run over several lines; stop when it reads as complete.
  for (end in seq(at, min(at + 40L, length(lines)))) {
    code <- lines[at:end]
    if (!inherits(try(parse(text = code), silent = TRUE), "try-error")) return(code)
  }
  lines[at]
}

# Saves a dated copy and a note. Never overwrites.
save_data <- function(data, name, to = c("raw", "clean"), note = NULL) {
  expression <- substitute(data)
  path <- .projects_current()
  name <- .projects_data_name(name)
  to <- match.arg(to)
  force(data)
  folder <- file.path(path, paste0("data_", to))
  if (!dir.exists(folder)) dir.create(folder)
  stem <- paste0(name, "_", format(Sys.Date()))
  copy <- 1L
  target <- function() file.path(folder, paste0(stem, if (copy > 1L) paste0("_", copy)))
  while (any(file.exists(paste0(target(), c(".rds", ".txt"))))) copy <- copy + 1L
  # Write under a temporary name, so an interrupted save leaves no broken copy.
  temporary <- tempfile(".saving-", tmpdir = folder)
  on.exit(unlink(temporary))
  saveRDS(data, temporary)
  if (!file.rename(temporary, paste0(target(), ".rds"))) stop("Could not save in ", folder, call. = FALSE)
  shape <- if (is.data.frame(data)) paste(nrow(data), "rows,", ncol(data), "columns") else class(data)[1L]
  source <- attr(data, "source")
  packages <- intersect(c("wrds", "dplyr", "RPostgres"), loadedNamespaces())
  versions <- vapply(packages, function(p) paste(p, getNamespaceVersion(p)), character(1))
  writeLines(c(paste("Data:", basename(target())), paste("Project:", basename(path)),
    paste("Saved:", format(Sys.time(), "%Y-%m-%d %H:%M %Z")), paste("Contents:", shape),
    if (is.data.frame(data)) paste("Columns:", paste(names(data), collapse = ", ")),
    if (is.character(source)) paste("Source:", paste(source, collapse = "; ")),
    if (!is.null(note)) paste("Note:", paste(note, collapse = " ")),
    paste("R:", paste(c(as.character(getRversion()), versions), collapse = ", ")),
    "", "Made by:", paste0("  ", .projects_code(expression))), paste0(target(), ".txt"))
  cat("Saved ", shape, " to ", basename(path), "/", basename(folder), "/", basename(target()), ".rds\n", sep = "")
  invisible(paste0(target(), ".rds"))
}

# load_data() lists; load_data("name") loads the newest copy.
load_data <- function(name = NULL, from = c("any", "raw", "clean"), date = NULL) {
  path <- .projects_current()
  from <- match.arg(from)
  files <- .projects_files(path)
  if (from != "any") files <- files[files$folder == paste0("data_", from), ]
  if (is.null(name)) {
    if (!nrow(files)) cat("No saved data yet.\n")
    else print(files[order(files$name, files$folder, files$date, files$copy), c("name", "folder", "date", "copy")],
               row.names = FALSE)
    return(invisible(files))
  }
  # Older files may have names save_data() would not allow, so match, not check.
  hits <- files[files$name %in% name, ]
  if (identical(date, "none")) hits <- hits[is.na(hits$date), ]
  else if (!is.null(date)) hits <- hits[hits$date %in% as.Date(date), ]
  if (!nrow(hits)) stop("No saved data called \"", paste(name, collapse = ", "), "\"",
                        if (!is.null(date)) paste0(" from ", date), ". Type load_data() to list.", call. = FALSE)
  # Raw and cleaned data are different things: do not guess between them.
  if (length(unique(hits$folder)) > 1L) {
    stop("\"", name, "\" is in both data_raw and data_clean. Add from = \"raw\" or from = \"clean\".", call. = FALSE)
  }
  # A file without a date could be older or newer than the dated ones.
  if (anyNA(hits$date) && !all(is.na(hits$date))) {
    stop("\"", name, "\" has copies with and without dates. Add date = \"",
         max(hits$date, na.rm = TRUE), "\" for the newest dated copy, or date = \"none\".", call. = FALSE)
  }
  newest <- hits[order(hits$date, hits$copy), ]
  newest <- newest[nrow(newest), ]
  cat("Loaded ", basename(dirname(newest$file)), "/", basename(newest$file), "\n", sep = "")
  invisible(readRDS(newest$file))
}

# Typing `projects` lists folders as they are now.
.projects_print <- function(x, ...) {
  root <- .projects_root()
  names <- .projects_names()
  if (!length(names)) {
    cat("No projects yet. Make one with new_project(\"name\").\n")
    return(invisible(x))
  }
  info <- lapply(file.path(root, names), function(p) {
    # renv libraries are installed packages, not project work.
    files <- list.files(p, recursive = TRUE, full.names = TRUE)
    files <- files[!startsWith(files, file.path(p, "renv", ""))]
    d <- file.info(files, extra_cols = FALSE)
    list(size = sum(d$size, na.rm = TRUE),
         changed = if (length(files)) format(max(d$mtime, na.rm = TRUE), "%Y-%m-%d") else "empty")
  })
  size <- vapply(info, function(i) {
    if (i$size >= 1e9) sprintf("%.1f GB", i$size / 1e9) else if (i$size >= 1e6) sprintf("%.0f MB", i$size / 1e6)
    else sprintf("%.0f KB", i$size / 1e3)
  }, character(1))
  here <- .GlobalEnv$.wrds_session$project
  mark <- if (is.null(here)) " " else ifelse(file.path(root, names) == here, "*", " ")
  cat("\nProjects in ", root, "\n", sep = "")
  cat(sprintf(" %s %-42s %9s  %s\n", mark, c("Project", names)[-1L], size,
              vapply(info, `[[`, character(1), "changed")), sep = "")
  cat("\nJoin one with join_project(\"part of the name\")", if (!is.null(here)) "   * = joined", "\n", sep = "")
  invisible(x)
}

.projects_setup <- function() {
  registerS3method("print", "research_projects", .projects_print, envir = baseenv())
  registerS3method("$", "research_projects", function(x, name) {
    hit <- .projects_match(name)
    if (length(hit) == 1L) hit else NULL
  }, envir = baseenv())
  registerS3method(".DollarNames", "research_projects", function(x, pattern = "") {
    grep(pattern, .projects_names(), value = TRUE)
  }, envir = asNamespace("utils"))
  if (!exists("projects", envir = .GlobalEnv, inherits = FALSE)) {
    assign("projects", structure(list(), class = "research_projects"), envir = .GlobalEnv)
  }
}
