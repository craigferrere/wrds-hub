# Loaded by ~/.Rprofile. No packages, credentials, or network are used at startup.
local({
  source_files <- unlist(lapply(sys.frames(), function(frame) {
    if (exists("ofile", envir = frame, inherits = FALSE)) frame$ofile else NULL
  }))
  hub <- normalizePath(file.path(dirname(source_files[length(source_files)]), ".."), mustWork = TRUE)
  options(wrds.hub = hub)
  sys.source(file.path(hub, "R", "hub.R"), envir = .GlobalEnv)
  sys.source(file.path(hub, "R", "help.R"), envir = .GlobalEnv)
  sys.source(file.path(hub, "R", "identifiers.R"), envir = .GlobalEnv)
  sys.source(file.path(hub, "R", "company-search.R"), envir = .GlobalEnv)
  sys.source(file.path(hub, "R", "pick-company.R"), envir = .GlobalEnv)
  sys.source(file.path(hub, "R", "prices.R"), envir = .GlobalEnv)
  sys.source(file.path(hub, "R", "projects.R"), envir = .GlobalEnv)
  sys.source(file.path(hub, "R", "links.R"), envir = .GlobalEnv)
  sys.source(file.path(hub, "R", "missing-owners.R"), envir = .GlobalEnv)
  sys.source(file.path(hub, "R", "owners.R"), envir = .GlobalEnv)
  sys.source(file.path(hub, "R", "manager-families.R"), envir = .GlobalEnv)
  sys.source(file.path(hub, "R", "ownership-composition.R"), envir = .GlobalEnv)
  sys.source(file.path(hub, "R", "index-members.R"), envir = .GlobalEnv)
  sys.source(file.path(hub, "R", "owner-traits.R"), envir = .GlobalEnv)
  sys.source(file.path(hub, "R", "insiders.R"), envir = .GlobalEnv)
  sys.source(file.path(hub, "R", "schedule-13d.R"), envir = .GlobalEnv)
  sys.source(file.path(hub, "R", "owner-holdings.R"), envir = .GlobalEnv)
  sys.source(file.path(hub, "R", "owner-changes.R"), envir = .GlobalEnv)
  sys.source(file.path(hub, "R", "owner-panel.R"), envir = .GlobalEnv)
  sys.source(file.path(hub, "R", "risk.R"), envir = .GlobalEnv)
  sys.source(file.path(hub, "R", "deals.R"), envir = .GlobalEnv)
  sys.source(file.path(hub, "R", "meetings.R"), envir = .GlobalEnv)
  sys.source(file.path(hub, "R", "fund-votes.R"), envir = .GlobalEnv)
  sys.source(file.path(hub, "R", "securities.R"), envir = .GlobalEnv)
  if (!exists(".wrds_session", envir = .GlobalEnv, inherits = FALSE)) {
    assign(".wrds_session", new.env(parent = emptyenv()), envir = .GlobalEnv)
    .GlobalEnv$.wrds_session$connection <- NULL
  }
  # Leave an existing user's object alone when manually sourcing this file.
  if (!exists("wrds", envir = .GlobalEnv, inherits = FALSE)) {
    makeActiveBinding("wrds", function(value) {
      if (!missing(value)) {
        .GlobalEnv$.wrds_session$connection <- value
        return(invisible(value))
      }
      wrds_start(reference = is.null(.GlobalEnv$.wrds_session$connection))
    }, .GlobalEnv)
  }
  .projects_setup()
  if (interactive()) message("WRDS hub ready: type wrds to connect; projects to list projects; wrds_help() for reference.")
})
