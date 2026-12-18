# Run from research-tools. Exercise the snapshot comparisons used in flow studies.
source("wrds-hub/R/startup.R")
before <- tibble::tibble(
  deal = c("a", "a", "a", "b"), mgrno = c(1, 2, 2, 5),
  shares_adj = c(10, 12, 8, 9), TSO = 100
)
after <- tibble::tibble(
  deal = c("a", "a", "a", "c"), mgrno = c(1, 2, 3, 7),
  shares_adj = c(0, 25, 5, 12), TSO = 120
)
out <- compare_owner_snapshots(before, after, by = "deal", tso_before = "TSO", tso_after = "TSO")
a <- subset(out$summary, deal == "a")
stopifnot(a$n_entrants == 1L, a$n_exiters == 1L, a$n_stayers == 1L,
          a$shares_entry == 5, a$shares_exit == 10, a$shares_stayer_change == 5,
          a$shares_net == 0, a$jaccard == 1 / 3,
          isTRUE(all.equal(a$cosine, 500 / sqrt(500 * 650))),
          isTRUE(all.equal(a$ownership_change_pp, a$flow_change_pp + a$denominator_effect_pp)),
          out$positions$flow_type[out$positions$deal == "a" & out$positions$holder_id == "1"] == "Exiter",
          subset(out$summary, deal == "b")$n_exiters == 1L,
          subset(out$summary, deal == "c")$n_entrants == 1L,
          subset(out$summary, deal == "b")$jaccard == 0,
          is.na(subset(out$summary, deal == "b")$cosine))
empty <- before[0, ]
stopifnot(nrow(compare_owner_snapshots(empty, empty)$positions) == 0L,
          is.na(compare_owner_snapshots(empty, empty)$summary$jaccard),
          nrow(compare_owner_snapshots(empty, empty, by = "deal")$summary) == 0L)
attr(empty, "coverage") <- data.frame(status = "quarter unavailable in S34")
stopifnot(inherits(try(compare_owner_snapshots(before, empty), silent = TRUE), "try-error"))
stopifnot(any(grepl("compare_owner_snapshots",
                    capture.output(wrds_help("ownership_composition")), fixed = TRUE)))
cat("PASS: explicit zeros, missing positions, repeated IDs, overlap, denominator effects, and unavailable quarters.\n")
