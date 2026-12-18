# Reusable table-formatting helpers

# Add reusable gt, modelsummary, or LaTeX functions here.

# Works for tibbles and plain data frames
print_all <- function(x) {
  print(
    if (is.data.frame(x)) tibble::as_tibble(x) else x,
    n = Inf,
    width = Inf
  )

  invisible(x)
}


glimpse_all <- function(x) {
  dplyr::glimpse(x)

  invisible(x)
}

print_objects <- function(...) {
  objs <- list(...)
  
  for (obj in objs) {
    print(
      obj,
      n = Inf,
      width = Inf
    )
    cat("\n")
  }
  
  invisible(objs)
}