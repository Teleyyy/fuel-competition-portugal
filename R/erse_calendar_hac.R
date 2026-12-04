# Calendar-week HAC for OLS after projecting out all fixed effects.
erse_calendar_hac <- function(x_within, residual, week, bandwidth = 4L) {
  stopifnot(is.matrix(x_within), nrow(x_within) == length(residual),
            nrow(x_within) == length(week), inherits(week, "Date"),
            !anyNA(week), all(is.finite(x_within)), all(is.finite(residual)),
            length(bandwidth) == 1L, is.finite(bandwidth),
            bandwidth >= 0, bandwidth == floor(bandwidth))
  offsets <- as.integer(week - min(week))
  stopifnot(all(offsets %% 7L == 0L))
  tick <- offsets %/% 7L
  observed <- sort(unique(tick))
  stopifnot(length(observed) > bandwidth)
  weekly_scores <- rowsum(x_within * as.numeric(residual), tick, reorder = TRUE)
  stopifnot(identical(as.integer(rownames(weekly_scores)), observed))
  meat <- crossprod(weekly_scores)
  for (lag in seq_len(bandwidth)) {
    earlier <- match(observed - lag, observed)
    pairs <- !is.na(earlier)
    lead_lag <- crossprod(weekly_scores[pairs, , drop = FALSE],
                          weekly_scores[earlier[pairs], , drop = FALSE])
    meat <- meat + (1 - lag / (bandwidth + 1)) * (lead_lag + t(lead_lag))
  }
  scale <- sqrt(colSums(x_within^2))
  stopifnot(all(scale > 0))
  standardized <- sweep(x_within, 2L, scale, "/")
  bread <- chol2inv(chol(crossprod(standardized))) / outer(scale, scale)
  covariance <- bread %*% meat %*% bread
  covariance <- (covariance + t(covariance)) / 2
  dimnames(covariance) <- rep(list(colnames(x_within)), 2L)
  list(covariance = covariance, observed_weeks = length(observed),
       weekly_scores = weekly_scores, calendar_offsets = observed)
}
