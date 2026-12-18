# Run from research-tools. Uses a temporary folder, never the real projects.
source("wrds-hub/R/startup.R")
stopifnot(basename(.projects_root()) == "research-projects")
root <- tempfile("projects-"); dir.create(root)
options(wrds.projects = root)
for (d in c("corwin-analysis", "merger-agreement-leakage", "moom-tested", ".hidden")) dir.create(file.path(root, d))
quiet <- function(x) { invisible(capture.output(v <- x)); invisible(v) }
fails <- function(x) inherits(try(x, silent = TRUE), "try-error")
options(show.error.messages = FALSE)
start <- getwd(); prompt <- getOption("prompt")
stopifnot(identical(.projects_names(), c("corwin-analysis", "merger-agreement-leakage", "moom-tested")))

# Not in a project: nothing can be saved or loaded.
stopifnot(fails(save_data(1, "x")), fails(load_data("x")))

# Joining by part of the name
quiet(join_project("corwin")); stopifnot(basename(getwd()) == "corwin-analysis", getOption("prompt") == "corwin-analysis> ")
stopifnot(fails(join_project("zzz")), fails(join_project("m")), basename(getwd()) == "corwin-analysis")
quiet(join_project("Agreement Leakage")); stopifnot(basename(getwd()) == "merger-agreement-leakage")
.wrds_can_ask <- function() TRUE
replies <- c("9", "2"); .wrds_ask <- function(q) { a <- replies[1L]; replies <<- replies[-1L]; a }
quiet(join_project("m")); stopifnot(basename(getwd()) == "moom-tested")
replies <- "0"; quiet(join_project()); stopifnot(basename(getwd()) == "moom-tested")
.wrds_can_ask <- function() FALSE

# Saving never overwrites; loading gets the newest
.projects_history <- function() c("owners <- 1", "owners <- get_owners(", "  \"2024-12-31\")", "owners == 2")
owners <- data.frame(a = 1:2); attr(owners, "source") <- "tr_13f"
f1 <- quiet(save_data(owners, "ford_owners", note = "first try"))
owners$a <- 3:4
f2 <- quiet(save_data(owners, "ford_owners"))
stopifnot(f1 != f2, readRDS(f1)$a[1L] == 1L, quiet(load_data("ford_owners"))$a[1L] == 3L, !dir.exists("data_clean"))
txt <- readLines(sub("rds$", "txt", f1))
stopifnot(any(grepl("Note: first try", txt)), any(grepl("Source: tr_13f", txt)), any(grepl("2 rows, 1 columns", txt)),
          identical(utils::tail(txt, 2L), c("  owners <- get_owners(", "    \"2024-12-31\")")))
for (i in 3:11) quiet(save_data(i, "ford_owners"))
stopifnot(quiet(load_data("ford_owners")) == 11)                     # copy 11 beats copy 9
saveRDS("future", file.path("data_raw", "ford_owners_2099-01-01.rds"))
stopifnot(quiet(load_data("ford_owners")) == "future",
          quiet(load_data("ford_owners", date = Sys.Date())) == 11)
quiet(save_data(data.frame(b = 1)[, "b"], "calc"))
stopifnot(any(grepl("data.frame(b = 1)[, \"b\"]", readLines(paste0("data_raw/calc_", Sys.Date(), ".txt")), fixed = TRUE)))
quiet(save_data(5, "ford"));  stopifnot(quiet(load_data("ford")) == 5)  # not confused with ford_owners
quiet(save_data(6, "ford", to = "clean"))
stopifnot(fails(load_data("ford")), quiet(load_data("ford", from = "clean")) == 6)
saveRDS("old", file.path("data_raw", "legacy.rds")); stopifnot(quiet(load_data("legacy")) == "old")
saveRDS("plain", "data_raw/mix.rds"); saveRDS("dated", "data_raw/mix_2026-07-02.rds"); saveRDS(1, "data_raw/a.csv.rds")
stopifnot(fails(load_data("mix")), quiet(load_data("mix", date = "none")) == "plain",
          quiet(load_data("mix", date = "2026-07-02")) == "dated", quiet(load_data("a.csv")) == 1)
stopifnot(fails(save_data(1, "../escape")), fails(save_data(1, "")), fails(load_data("nope")),
          fails(save_data(stop("bad"), "bad")), !length(list.files("data_raw", "^bad|saving", all.files = TRUE)),
          nrow(quiet(load_data())) > 10L)

# Listing, autocomplete and $
shown <- capture.output(print(projects))
stopifnot(any(grepl("moom-tested", shown)), any(grepl("\\* moom-tested", shown)), !any(grepl("hidden", shown)),
          identical(projects$corwin, "corwin-analysis"), is.null(projects$zzz),
          identical(utils::.DollarNames(projects, "^m"), c("merger-agreement-leakage", "moom-tested")))

# Leaving returns to where the session began, even after switching projects
quiet(leave_project()); stopifnot(getwd() == start, identical(getOption("prompt"), prompt), fails(save_data(1, "x")))
quiet(leave_project())

# New projects
quiet(new_project("Board Votes"))
stopifnot(basename(getwd()) == "board-votes", all(dir.exists(c("data_raw", "data_clean", "scripts", "outputs/tables"))),
          fails(new_project("board-votes")), fails(new_project("../x")), fails(new_project("")),
          !fails(parse("scripts/01_get_data.R")))
# The session object survives reloading the hub.
setwd(start); source("wrds-hub/R/startup.R"); stopifnot(basename(.projects_current()) == "board-votes")
quiet(leave_project()); unlink(root, recursive = TRUE)
cat("PASS: joining, choosing, saving, notes, loading, listing, autocomplete, leaving, new projects.\n")
