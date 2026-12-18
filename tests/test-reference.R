# Regression: use the real shortcut and wrds_start(), without credentials/network.
source("wrds-hub/R/startup.R")
library(DBI)
methods::setClass("WrdsReferenceTestConnection", contains = "DBIConnection")
methods::setMethod("dbIsValid", "WrdsReferenceTestConnection", function(dbObj, ...) TRUE)
fake <- methods::new("WrdsReferenceTestConnection")
original_loader <- wrds_load_tools
# Simulate startup establishing a connection before the reference is printed.
wrds_load_tools <- function() .wrds_session$connection <- fake
output <- capture.output(connection <- wrds)
stopifnot(identical(connection, fake),
          any(grepl("wrds_catalog_refresh()", output, fixed = TRUE)),
          any(grepl("wrds_search", output, fixed = TRUE)),
          any(grepl("wrds_stop()", output, fixed = TRUE)))
# Explicit reference requests still work with a connection already present.
stopifnot(length(capture.output(wrds_start(reference = FALSE))) == 0L,
          any(grepl("wrds_help()", capture.output(wrds_start()), fixed = TRUE)))
.wrds_session$connection <- NULL
wrds_load_tools <- original_loader
cat("PASS: bare wrds prints essential commands on first connection; explicit reference control works.\n")
