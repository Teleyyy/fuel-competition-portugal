source("R/erse_calendar_hac.R")

# Six rows, five observed weeks, a missing Monday, and a repeated week.
week <- as.Date("2025-01-06") + 7 * c(0, 0, 1, 3, 4, 5)
x <- cbind(a = c(1, -2, 3, 2, 0, -2), b = c(1, 2, -1, -3, 2, -1))
residual <- c(1, 1, -1, 2, -2, 1)
distance <- abs(outer(as.numeric(week), as.numeric(week), "-")) / 7
bread <- solve(crossprod(x))
score <- x * residual

for (lag in c(0L, 1L, 2L, 4L)) {
  kernel <- pmax(1 - distance / (lag + 1), 0)
  expected <- bread %*% crossprod(score, kernel %*% score) %*% bread
  actual <- erse_calendar_hac(x, residual, week, lag)
  stopifnot(isTRUE(all.equal(actual$covariance, expected, tolerance = 1e-12)),
            actual$observed_weeks == 5L)
}

# Compressing the calendar must change the result. Reordering rows must not.
compressed <- min(week) + 7 * (match(week, sort(unique(week))) - 1L)
stopifnot(!isTRUE(all.equal(erse_calendar_hac(x, residual, week, 1L)$covariance,
                            erse_calendar_hac(x, residual, compressed, 1L)$covariance)))
order <- c(6, 2, 3, 5, 1, 4)
stopifnot(isTRUE(all.equal(erse_calendar_hac(x, residual, week, 2L)$covariance,
                            erse_calendar_hac(x[order, ], residual[order], week[order], 2L)$covariance)))
invalid <- try(erse_calendar_hac(x, residual, week + c(1, 0, 0, 0, 0, 0), 2L), silent = TRUE)
stopifnot(inherits(invalid, "try-error"))
cat("PASS: calendar HAC agrees with dense reference and preserves gaps.\n")
