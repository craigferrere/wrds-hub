# Run from research-tools. No login: WRDS answers are replaced by fixed data.
source("wrds-hub/R/startup.R")
wrds_load_tools()

# Ranking
score <- function(q, n) .wrds_name_score(q, n)$score
stopifnot(score("Ford Motor Company", "FORD MOTOR CO") == 100, score("Ford", "FORD MOTOR CO") == 90,
          score("Ford", "AFFORDABLE ROBOTIC") == 50, score("Microsft", "MICROSOFT CORP") == 75,
          score("Ford", NA) == 0, identical(.wrds_search_words("Macy's, Inc."), "macys"),
          identical(.wrds_search_words("The Group"), c("the", "group")))
frames <- list(data.frame(gvkey = c("004839", "062262"), conm = c("FORD MOTOR CO", "FORWARD INDUSTRIES INC"),
                          ticker = c("F", "FORD")),
               data.frame(gvkey = c(NA, "062262"), permno = 37381, comnam = "FORWARD INDUSTRIES INC"))
size <- data.frame(candidate_id = c("gvkey:004839", "gvkey:062262"), peak_cap = c(8e7, 5e4))
r <- .wrds_id_candidates(frames, "Ford", 10L, size)
stopifnot(r$gvkey[1L] == "004839", nrow(r) == 2L)
tickers <- list(data.frame(gvkey = c("004839", "004517"), ticker = c("F", NA), secstat = "A"),
                data.frame(gvkey = c("004517", "000009"), conm = c("F P L GROUP INC", "OLD F CORP"),
                           ticker = c(NA, "F")))
r <- .wrds_id_candidates(tickers, "F", 10L, data.frame(candidate_id = "gvkey:004517", peak_cap = 9e7))
stopifnot(r$gvkey[1L] == "004839", r$match_evidence[1L] == "ticker match",
          r$match_evidence[r$gvkey == "000009"] == "former ticker", .wrds_ticker("brk-b") == "BRK.B")
ids <- list(data.frame(gvkey = "037833", conm = "COMPASS"), data.frame(gvkey = "001690", cusip = "037833100"))
r <- .wrds_id_candidates(ids, "037833", 10L)
stopifnot(setequal(r$match_evidence, c("GVKEY match", "CUSIP match")))
stopifnot(nrow(.wrds_id_candidates(list(data.frame()), "x", 5L)) == 0L)

# Picker: scripted answers
ranked <- tibble::tibble(candidate_id = paste0("gvkey:00000", 1:3), company_name = c("A", "B", "C"),
  gvkey = paste0("00000", 1:3), permno = NA_character_, match_score = 3:1, match_evidence = "same name")
searched <- character()
.wrds_company_search <- function(con, query, fetch, ...) {
  searched <<- c(searched, query)
  list(ranked = if (query == "none") ranked[0L, ] else ranked)
}
.wrds_company_details <- function(con, gvkey = character(), permno = character()) tibble::tibble(
  company_name = paste("Co", gvkey), ticker = NA_character_, status = "active", gvkey = as.character(gvkey),
  permno = NA_character_, cusip6 = NA_character_, cik = NA_character_)[seq_along(gvkey), ]
answers <- character()
.wrds_ask <- function(question) { a <- answers[1L]; answers <<- answers[-1L]; stopifnot(!is.na(a)); a }
.wrds_can_ask <- function() TRUE
pick <- function(replies, ...) {
  answers <<- replies
  invisible(capture.output(result <- pick_company(..., con = NULL)))
  stopifnot(!length(answers))
  result
}
stopifnot(pick("2", "x")$gvkey == "000002",
          pick(c("m", "3"), "x", show = 2L)$gvkey == "000003",
          pick(c("9", "1"), "x", show = 2L)$gvkey == "000001",
          pick("0", "x")$status == "skipped", pick("", "none")$status == "skipped",
          pick(c("other", "1"), "x")$gvkey == "000001", "other" %in% searched,
          identical(pick(c("1", "0"), c("x", "y"))$gvkey, c("000001", NA)),
          pick(character(), "x", choice = 2)$gvkey == "000002",
          pick(character(), gvkey = 4839)$gvkey == "004839")
.wrds_can_ask <- function() FALSE
for (bad in list(quote(pick_company("x", con = NULL)), quote(pick_company(con = NULL)),
                 quote(pick_company("x", gvkey = "1", con = NULL)), quote(pick_company(gvkey = "abc", con = NULL))))
  stopifnot(inherits(try(eval(bad), silent = TRUE), "try-error"))
cat("PASS: ranking, spelling, CUSIP and GVKEY clash, picker answers, skipping, script mode.\n")
