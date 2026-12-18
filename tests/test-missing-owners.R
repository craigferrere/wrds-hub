# Run from research-tools. No login: WRDS answers are replaced by fixed data.
source("wrds-hub/R/startup.R")
wrds_load_tools()

# Dates
d <- as.Date(c("2024-03-31", "2024-02-15", "2024-12-31", "2025-01-01", NA))
stopifnot(identical(as.character(.wrds_owner_quarter(d)), c("2024-03-31", "2023-12-31", "2024-12-31", "2024-12-31", NA)))
shifted <- .wrds_shift_quarter(as.Date("2024-12-31"), -1)
stopifnot(shifted == as.Date("2024-09-30"), .wrds_shift_quarter(as.Date("2024-12-31"), 1) == as.Date("2025-03-31"))

# Owner 1 is always there. 2 vanishes in Q2 and returns; 3 vanishes for good;
# 4 is under 1%; 5 holds too few stocks.
quarters <- as.Date(c("2023-12-31", "2024-03-31", "2024-06-30", "2024-09-30", "2024-12-31", "2025-03-31", "2025-06-30"))
has <- list(`1` = 1:7, `2` = c(1:2, 4:7), `3` = 1:2, `4` = 1:2, `5` = 1:2)
shares <- c(`1` = 9e5, `2` = 4e4, `3` = 3e4, `4` = 5e3, `5` = 5e4)
stocks <- c(`1` = 900L, `2` = 800L, `3` = 700L, `4` = 600L, `5` = 20L)
asked <- 0L
.wrds_owner_query <- function(con, sql) {
  asked <<- asked + 1L
  rows <- do.call(rbind, lapply(names(has), function(m) data.frame(rdate = quarters[has[[m]]], mgrno = as.numeric(m))))
  rows$fdate <- rows$rdate
  rows <- rows[vapply(as.character(rows$rdate), grepl, logical(1L), x = as.character(sql), fixed = TRUE), ]
  m <- as.character(rows$mgrno)
  if (grepl("s34type1", sql)) { rows$mgrname <- paste("OWNER", m)[seq_along(m)]; rows }
  else data.frame(fdate = rows$fdate, mgrno = rows$mgrno, stocks = stocks[m], shares = shares[m])
}
con <- DBI::ANSI()
m <- missing_owners("2024-06-30", con = con)
stopifnot(identical(m$manager_number, c(2, 3)), identical(m$came_back, c("yes", "no")),
          all(m$last_seen == as.Date("2024-03-31")), m$percent_before[1L] > 3)
n <- asked
stopifnot(nrow(missing_owners("2024-06-30", con = con)) == 2L)
# Quarters with data are kept; only quarters without data are asked for again.
stopifnot(asked - n <= 1L)
m <- missing_owners("2024-09-30", con = con)
stopifnot(identical(m$manager_number, 3), m$came_back == "too soon to know")
stopifnot(nrow(missing_owners("2023-12-31", con = con)) == 0L, nrow(missing_owners("2030-03-31", con = con)) == 0L)

# Warning
w <- tryCatch(.wrds_warn_missing_owners(con, as.Date("2024-06-30")), warning = conditionMessage)
stopifnot(grepl("OWNER 2", w), grepl("Came back later: yes", w), grepl("may be missing", w), !grepl("OWNER 4|OWNER 5", w))
stopifnot(is.null(tryCatch(.wrds_warn_missing_owners(con, as.Date("2024-03-31")), warning = conditionMessage)))
options(wrds.check_owners = FALSE)
stopifnot(is.null(tryCatch(.wrds_warn_missing_owners(con, as.Date("2024-06-30")), warning = conditionMessage)))
options(wrds.check_owners = NULL)
# Known problem quarters
w <- tryCatch(.wrds_warn_known_gaps(as.Date(c("2010-03-31", "2024-12-31"))), warning = conditionMessage)
stopifnot(grepl("2010-03-31: about 91%", w), !grepl("2024", w), is.null(.wrds_warn_known_gaps(as.Date("2024-12-31"))))
# A failed check must not stop the lookup.
.wrds_owner_query <- function(con, sql) stop("no access")
rm(list = ls(.wrds_owner_totals), envir = .wrds_owner_totals)
stopifnot(is.null(suppressMessages(.wrds_warn_missing_owners(con, as.Date("2024-06-30")))))
cat("missing owners ok\n")
