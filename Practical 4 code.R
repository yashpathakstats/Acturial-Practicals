# Distribution of number of claims
N <- c(0, 1, 3)
pN <- c(0.5, 0.4, 0.1)

# Distribution of individual claim amount
X <- c(1, 10)
pX <- c(0.9, 0.1)

# Expected number of claims
EN <- sum(N * pN)

# Expected individual claim
EX <- sum(X * pX)

# Expected aggregate claim
ES <- EN * EX

# Three times the expected aggregate claim
threshold <- 3 * ES

# Aggregate claim probabilities
# N = 0
S0 <- c(0)
pS0 <- c(pN[1])

# N = 1
S1 <- X
pS1 <- pN[2] * pX

# N = 3
S3 <- c(3, 12, 21, 30)
pS3 <- pN[3] * c(
  0.9^3,
  3 * 0.9^2 * 0.1,
  3 * 0.9 * 0.1^2,
  0.1^3
)

# Combine aggregate claim distribution
S <- c(S0, S1, S3)
pS <- c(pS0, pS1, pS3)

# Probability that aggregate claims exceed 3 times expected claims
prob <- sum(pS[S > threshold])

cat("E(N) =", EN, "\n")
cat("E(X) =", EX, "\n")
cat("E(S) =", ES, "\n")
cat("3E(S) =", threshold, "\n")
cat("P(S > 3E(S)) =", prob, "\n")