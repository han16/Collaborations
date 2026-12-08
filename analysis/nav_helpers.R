# code/nav_helpers.R
year_nav <- function(current_year, all_years = 2026:2021) {
  idx <- match(current_year, all_years)
  parts <- c("[← All Years](index.html)")
  
  if (!is.na(idx) && idx > 1) {
    prev_yr <- all_years[idx - 1]
    parts <- c(parts, sprintf("[← %d](%d.html)", prev_yr, prev_yr))
  }
  if (!is.na(idx) && idx < length(all_years)) {
    next_yr <- all_years[idx + 1]
    parts <- c(parts, sprintf("[%d →](%d.html)", next_yr, next_yr))
  }
  
  cat(paste(parts, collapse = " | "), "\n\n")
}