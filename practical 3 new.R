n <- c(50, 60, 40, 50)
b <- c(1, 2, 3, 4)
q <- c(0.01, 0.02, 0.03, 0.04)

mu <- sum(n * b * q)

variance <- sum(n * b^2 * q * (1 - q))

sd <- sqrt(variance)

z <- qnorm(0.95)

s95 <- ceiling(mu + z * sd - 0.5)

theta <- s95 / mu - 1

cat("Mean of total claims =", mu, "\n")
cat("Variance of total claims =", variance, "\n")
cat("Standard deviation =", sd, "\n")
cat("95% percentile =", s95, "\n")
cat("Loading parameter theta =", theta, "\n")
cat("Loading percentage =", theta * 100, "%\n")