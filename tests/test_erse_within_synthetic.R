# Independent small reference for the proposed within fit and calendar inference.
source("R/erse_calendar_hac.R")
set.seed(104L)
grid <- expand.grid(site = factor(seq_len(36)), time = setdiff(seq_len(50), c(9, 24, 25)))
grid <- grid[runif(nrow(grid)) > .14, ]
grid$week <- as.Date("2024-01-01") + 7L * (grid$time - 1L)
bands <- matrix(sample(0:12, 36L * 3L, replace = TRUE), 36L, 3L)
shifts <- matrix(rnorm(50L * 8L), 50L, 8L)
x <- do.call(cbind, lapply(seq_len(3), function(i) {
  shifts[grid$time, ] * bands[as.integer(grid$site), i]
}))
colnames(x) <- paste0("b", rep(seq_len(3), each = 8L), "_", seq_len(8L))
fe <- model.matrix(~ site + factor(time), grid)
within <- function(z) qr.resid(qr(fe), z)
xw <- within(x)
stopifnot(qr(xw)$rank == 24L)
truth <- seq_len(24L)/100
# Orthogonal noise makes the population target exactly recoverable in this fixture.
noise <- qr.resid(qr(cbind(fe, x)), rnorm(nrow(grid)))
y <- as.numeric(fe %*% rnorm(ncol(fe)) + x %*% truth + noise)
fit <- lm.fit(xw, within(y))
reference <- lm.fit(cbind(fe, x), y)
stopifnot(max(abs(fit$coefficients - truth)) < 1e-10,
          max(abs(fit$coefficients - tail(reference$coefficients, 24L))) < 1e-10,
          max(abs(fit$residuals - reference$residuals)) < 1e-10)
v <- erse_calendar_hac(xw, fit$residuals, grid$week, 4L)$covariance
c4_near_minus_far <- rep(0, 24)
c4_near_minus_far[1:4] <- 10
c4_near_minus_far[17:20] <- -10
stopifnot(abs(sum(c4_near_minus_far * fit$coefficients) + 6.4) < 1e-10,
          as.numeric(c4_near_minus_far %*% v %*% c4_near_minus_far) > 0)
cat("PASS: known coefficients, within/full OLS and a cumulative contrast on a gapped panel.\n")
