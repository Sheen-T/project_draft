#' Main effects plot
#' @param x repfact_fit
#' @export
main_effects_plot <- function(x) {
  stopifnot(inherits(x, "repfact_fit"))
  df <- x$data
  resp <- all.vars(x$formula)[1]
  factors <- all.vars(terms(x$formula))[-1]
  agg <- lapply(factors, function(f){
    t <- aggregate(df[[resp]], list(level = df[[f]]), mean)
    t$factor <- f
    t
  })
  agg <- do.call(rbind, agg)
  names(agg)[3] <- "factor"
  ggplot(agg, aes(x = as.numeric(as.character(level)), y = x, group = factor)) +
    geom_point() + geom_line() +
    facet_wrap(~factor, scales = "free_y") +
    labs(x = "Level (-1, +1)", y = paste("Mean", resp), title = "Main Effects") +
    theme_minimal()
}

#' Interaction plots for all pairs
#' @param x repfact_fit
#' @export
interaction_plots <- function(x) {
  stopifnot(inherits(x, "repfact_fit"))
  df <- x$data
  resp <- all.vars(x$formula)[1]
  factors <- all.vars(terms(x$formula))[-1]
  pairs <- t(combn(factors, 2))
  plots <- vector("list", nrow(pairs))
  for (i in seq_len(nrow(pairs))) {
    A <- pairs[i,1]; B <- pairs[i,2]
    pdat <- aggregate(df[[resp]], list(A = df[[A]], B = df[[B]]), mean)
    names(pdat)[3] <- "mean_y"
    plots[[i]] <- ggplot(pdat, aes(x = as.numeric(as.character(A)), y = mean_y, group = B)) +
      geom_point() + geom_line() +
      labs(x = paste0(A," level (-1,+1)"), y = paste("Mean", resp),
           title = paste("Interaction:", A, "by", B)) +
      theme_minimal()
  }
  class(plots) <- c("repfact_plots","list")
  plots
}

#' Print method for list of ggplots
#' @export
print.repfact_plots <- function(x, ...) {
  for (p in x) print(p)
  invisible(x)
}

#' Cube plot (up to 3 factors) using FrF2::cubePlot
#' @param x repfact_fit
#' @export
cube_plot3 <- function(x) {
  stopifnot(inherits(x, "repfact_fit"))
  factors <- all.vars(terms(x$formula))[-1]
  if (length(factors) != 3) stop("cube_plot3 requires exactly 3 factors.")
  FrF2::cubePlot(x$fit, factors[1], factors[2], factors[3],
                 main = "Cube Plot (model means)")
}