#Practical 3
# Number of individuals in each class
n <- c(50, 60, 40, 50)

# Benefit amounts
b <- c(1, 2, 3, 4)

# Probability of death/claim
q <- c(0.01, 0.02, 0.03, 0.04)


# PART 1: EXPECTED TOTAL CLAIM

# Expected claim for one individual:
# E(X) = b*q

# Expected total claim:
ES <- sum(n * b * q)

cat("Expected total claim E(S) =", ES, "\n")


# PART 2: VARIANCE OF TOTAL CLAIM


# For one individual:
#
# Var(X) = b^2 * q * (1-q)

# Since individual claims are independent,
# the variances are added.

VarS <- sum(n * b^2 * q * (1 - q))

cat("Variance Var(S) =", VarS, "\n")


# Standard deviation
SD <- sqrt(VarS)

cat("Standard deviation SD(S) =", SD, "\n")


# PART 3: EXACT DISTRIBUTION OF TOTAL CLAIM

# Maximum possible total claim
maxS <- sum(n * b)

cat("Maximum possible claim =", maxS, "\n")


# p[s+1] = P(S = s)
# Initially, before considering any policies:
# P(S = 0) = 1

p <- numeric(maxS + 1)
p[1] <- 1


# Process each class of policyholders
for (k in 1:4) {
  
  # Process each individual in class k
  for (j in 1:n[k]) {
    
    newp <- numeric(maxS + 1)
    
    # Case 1: No claim
    newp <- newp + (1 - q[k]) * p
    
    # Case 2: Claim of b[k]
    newp[(b[k] + 1):(maxS + 1)] <-
      newp[(b[k] + 1):(maxS + 1)] +
      q[k] * p[1:(maxS + 1 - b[k])]
    
    # Update distribution
    p <- newp
  }
}


# PART 4: CHECK THAT PROBABILITIES SUM TO 1


cat("Sum of probabilities =", sum(p), "\n")


# PART 5: 95th PERCENTILE OF TOTAL CLAIMS

# Possible total claims
claims <- 0:maxS

# Cumulative distribution function
CDF <- cumsum(p)

# Find the first claim amount for which
# P(S <= s) >= 0.95

s95 <- claims[which(CDF >= 0.95)[1]]

cat("95% percentile of total claims =", s95, "\n")

# PART 6: CALCULATE THETA

# The company collects:
#
# (1 + theta) * E(S)
#
# and this is set equal to the 95th percentile.

theta <- s95 / ES - 1

cat("Theta =", theta, "\n")


# PART 7: PREMIUM/SHARE FOR EACH CLASS

# Individual expected claim in each class
individual_mean <- b * q

# Premium/share for one individual:
# (1 + theta) * E(X)

premium_per_person <- (1 + theta) * individual_mean

# Total premium collected from each class
total_premium_class <- n * premium_per_person

# Display results
results <- data.frame(
  Class = 1:4,
  Benefit = b,
  Probability = q,
  Number = n,
  Expected_Claim_Per_Person = individual_mean,
  Premium_Per_Person = premium_per_person,
  Total_Premium_Class = total_premium_class
)

print(results)


# PART 8: FINAL SUMMARY

cat("\n====================================\n")
cat("FINAL RESULTS\n")
cat("====================================\n")

cat("Expected total claim E(S) =", ES, "\n")
cat("Variance Var(S) =", VarS, "\n")
cat("Standard deviation =", SD, "\n")
cat("95% percentile =", s95, "\n")
cat("Theta =", theta, "\n")
cat("Loading percentage =", theta * 100, "%\n")