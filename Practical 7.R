
# PRACTICAL PROBLEM 7
# Calculation of Increase in Life Expectancy

# 1. Given initial life expectancy
e0 <- 10

# 2. Calculate omega
# Original life expectancy: e0 = omega / 2
omega <- 2 * e0

# 3. Original survival function
S <- function(x) {
  ifelse(x < 0, 1,
         ifelse(x < omega,
                1 - x / omega, 0))
}

# 4. New survival function
S_star <- function(x) {
  ifelse(x < 0, 0,
         ifelse(x <= 4, 1,
                ifelse(x <= omega,
                       (omega - x) / (omega - 4), 0)))
}

# 5. Calculate original life expectancy
original_life <- integrate(S,
                           lower = 0,
                           upper = omega)$value

# 6. Calculate new life expectancy
new_life <- integrate(S_star,
                      lower = 0,
                      upper = omega)$value

# 7. Calculate increase in life expectancy
increase <- new_life - original_life

# 8. Calculate percentage increase
percentage_increase <- (increase / original_life) * 100

# 9. Display results
cat("Omega =", omega, "\n")

cat("Original life expectancy =",
    original_life, "years\n")

cat("New life expectancy =",
    new_life, "years\n")

cat("Increase in life expectancy =",
    increase, "years\n")

cat("Percentage increase =",
    percentage_increase, "%\n")

# 10. Plot both survival functions
x <- seq(0, omega, length.out = 500)

plot(x, S(x), type = "l", lwd = 2,
     xlab = "Lifetime (years)",
     ylab = "Survival Probability",
     main = "Survival Functions of Television Sets",
     ylim = c(0, 1))

lines(x, S_star(x), col = "red", lwd = 2)

legend("topright",
       legend = c("Original television",
                  "New television"),
       col = c("black", "red"),
       lwd = 2,
       bty = "n")
