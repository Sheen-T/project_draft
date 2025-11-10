#' Fit a replicated 2^k factorial model with all interactions
#'
#' @param data data.frame containing response and factor columns
#' @param response character, name of the response column
#' @param factors character vector of factor column names (each should have two levels coded -1 and +1)
#' @return an object of class "repfact_fit" containing the `lm` fit and effect estimates
#' @export
fit_rep_factorial <- function(data, response, factors) {
  stopifnot(is.data.frame(data), length(response)==1, length(factors)>=1)
  df <- .ensure_pm1(data, factors)
  # build formula like: y ~ A*B*C
  rhs <- paste(factors, collapse="*")
  fmla <- as.formula(paste(response, "~", rhs))
  fit <- lm(fmla, data = df)
  # Yates scaling: effect = 2 * coefficient for coded -1/+1 design
  cf <- coef(fit)
  eff <- cf
  if ("(Intercept)" %in% names(eff)) {
    eff[names(eff)!="(Intercept)"] <- 2*eff[names(eff)!="(Intercept)"]
  }
  # confidence intervals for effects
  ci <- confint(fit)
  if ("(Intercept)" %in% rownames(ci)) {
    rownames(ci)[rownames(ci)=="(Intercept)"] <- "grand.mean"
  }
  rownames(eff)[1] <- "grand.mean"
  # scale CIs by 2 for non-intercept
  ci_eff <- ci
  if ("(Intercept)" %in% rownames(ci_eff)) {
    ci_eff <- rbind(ci_eff[setdiff(rownames(ci_eff), "(Intercept)"), , drop = FALSE]*2,
                    "grand.mean" = ci["(Intercept)", , drop = FALSE])
    # Reorder: grand.mean first
    ci_eff <- rbind("grand.mean"=ci["(Intercept)", , drop = FALSE], ci[setdiff(rownames(ci), "(Intercept)"), , drop = FALSE]*2)
  } else {
    ci_eff <- ci*2
  }
  res <- list(
    data = df,
    formula = fmla,
    fit = fit,
    effects = eff,
    effects_ci = ci_eff
  )
  class(res) <- "repfact_fit"
  res
}

#' Effect table
#' @param x repfact_fit
#' @export
effects_table <- function(x) {
  stopifnot(inherits(x, "repfact_fit"))
  eff <- x$effects
  # build a data.frame
  nm <- names(eff)
  val <- as.numeric(eff)
  out <- data.frame(term = nm, estimate = val, row.names = NULL, check.names = FALSE)
  # attach CIs if present
  if (!is.null(x$effects_ci)) {
    ci <- as.data.frame(x$effects_ci)
    names(ci) <- c("ci_low","ci_high")
    ci$term <- rownames(x$effects_ci)
    out <- merge(out, ci, by = "term", all.x = TRUE, sort = FALSE)
    out <- out[match(nm, out$term), ]
  }
  out
}

#' ANOVA-like summary with p-values
#' @param x repfact_fit
#' @export
anova_table <- function(x) {
  stopifnot(inherits(x, "repfact_fit"))
  sm <- summary(x$fit)
  an <- data.frame(term = rownames(sm$coef), sm$coef, check.names = FALSE)
  names(an) <- c("term","estimate","std.error","t.value","p.value")
  an$effect_estimate <- an$estimate
  idx <- an$term != "(Intercept)"
  an$effect_estimate[idx] <- 2*an$estimate[idx]
  an[an$term=="(Intercept)","term"] <- "grand.mean"
  an
}
