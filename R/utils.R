#' @keywords internal
.ensure_pm1 <- function(df, factors) {
  out <- df
  for (f in factors) {
    if (!is.factor(out[[f]])) out[[f]] <- as.factor(out[[f]])
    lev <- levels(out[[f]])
    # If levels are not -1 and 1, try to recode from (0,1) or text to (-1,1)
    if (!all(lev %in% c("-1","1"))) {
      # try to coerce to numeric
      suppressWarnings(num <- as.numeric(as.character(out[[f]])))
      if (all(num %in% c(-1,1))) {
        out[[f]] <- factor(num, levels = c(-1,1))
      } else if (all(num %in% c(0,1))) {
        out[[f]] <- factor(ifelse(num==0, -1, 1), levels = c(-1,1))
      } else {
        # fallback: first level -> -1, second -> 1
        out[[f]] <- factor(ifelse(out[[f]] == lev[1], -1, 1), levels = c(-1,1))
      }
    } else {
      out[[f]] <- factor(as.integer(as.character(out[[f]])), levels = c(-1,1))
    }
  }
  out
}