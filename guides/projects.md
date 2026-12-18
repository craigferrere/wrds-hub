# Projects

```r
projects                                # list project folders
join_project("corwin")                  # part of the name is enough
join_project()                          # choose from a list
owners <- get_owners("2024-12-31", cusip6, "345370")
save_data(owners, "ford_owners", note = "Ford, all holders")
owners <- load_data("ford_owners")      # newest copy
load_data()                             # list saved data
save_data(clean, "ford_owners_clean", to = "clean")
leave_project()
new_project("board-votes")
```

- Joining changes the working folder and the console prompt. It does not restart
  R or switch packages, so every hub function still works. Leaving undoes both.
- `save_data()` never overwrites. It adds today's date, then `_2`, `_3` and so on.
  Each save also gets a `.txt` note with the date, columns, package versions and
  the code that made the data. The code comes from the console history, so it can
  be missing. Add `note = "..."` when it matters.
- `load_data()` looks in `data_raw` and `data_clean` for `.rds` files. Use
  `from = "raw"` or `from = "clean"` if both have the name. If some copies have no
  date, it asks you to choose with `date = "2026-07-02"` or `date = "none"`.
- Saved WRDS data is licensed. The research folder's `.gitignore` keeps it out of git.
- To keep projects elsewhere: `options(wrds.projects = "/path/to/folder")`.

## renv

You do not need renv in every project. Use it when a paper is nearly done and its
results must be repeatable later, or when someone else will run the code.
