
# Actuarial Statistics: Practical Problem II
# Whole-life Annuity Due and Annuity Immediate
# Gompertz Law of Mortality with UDD assumption

# Given parameters
B <- 0.000015
c <- 1.096
delta <- 0.05

ages <- c(25, 30)
m_values <- c(2, 4, 12)

annual_payment <- 100

# ------------------------------------------------
# 1. Gompertz force of mortality
# ------------------------------------------------

mu <- function(x) {
  B * c^x
}

# ------------------------------------------------
# 2. One-year survival probability
# Under Gompertz law:
# p_x = exp[- integral_x^(x+1) B*c^s ds]
# ------------------------------------------------

p_one_year <- function(x) {
  exp(-B * (c^(x + 1) - c^x) / log(c))
}

# ------------------------------------------------
# 3. Survival probability for integer duration
# ------------------------------------------------

survival_integer <- function(x, k) {
  
  if (k == 0) return(1)
  
  ages_range <- x + 0:(k - 1)
  
  prod(sapply(ages_range, p_one_year))
}

# ------------------------------------------------
# 4. Survival probability for fractional duration
# Using UDD assumption
#
# t = k + r, where 0 <= r < 1
# ------------------------------------------------

survival_udd <- function(x, t) {
  
  k <- floor(t)
  r <- t - k
  
  p_k <- survival_integer(x, k)
  
  if (r == 0) {
    return(p_k)
  }
  
  p_next <- p_one_year(x + k)
  
  q_next <- 1 - p_next
  
  p_k * (1 - r * q_next)
}

# ------------------------------------------------
# 5. Whole-life annuity-due
# Payments at 0, 1/m, 2/m, ...
# ------------------------------------------------

annuity_due <- function(x, m) {
  
  payment <- annual_payment / m
  
  # Large upper limit approximates whole life
  k <- 0:(100 * m)
  
  t <- k / m
  
  survival_values <- sapply(
    t,
    function(time) survival_udd(x, time)
  )
  
  pv <- payment * exp(-delta * t) * survival_values
  
  sum(pv)
}

# ------------------------------------------------
# 6. Whole-life annuity-immediate
# Payments at 1/m, 2/m, ...
# ------------------------------------------------

annuity_immediate <- function(x, m) {
  
  payment <- annual_payment / m
  
  k <- 1:(100 * m)
  
  t <- k / m
  
  survival_values <- sapply(
    t,
    function(time) survival_udd(x, time)
  )
  
  pv <- payment * exp(-delta * t) * survival_values
  
  sum(pv)
}

# ------------------------------------------------
# 7. Calculate values for all ages and frequencies
# ------------------------------------------------

results <- expand.grid(
  Age = ages,
  m = m_values
)

results$Annuity_Due <- mapply(
  annuity_due,
  results$Age,
  results$m
)

results$Annuity_Immediate <- mapply(
  annuity_immediate,
  results$Age,
  results$m
)

# Display results
cat("Whole-Life Annuity Values\n")
print(results, row.names = FALSE)

# Rounded results
cat("\nRounded Results:\n")
results$Annuity_Due <- round(results$Annuity_Due, 4)
results$Annuity_Immediate <- round(
  results$Annuity_Immediate, 4
)

print(results, row.names = FALSE)

# ------------------------------------------------
# 8. Results in separate tables
# ------------------------------------------------

due_table <- reshape(
  results[, c("Age", "m", "Annuity_Due")],
  idvar = "Age",
  timevar = "m",
  direction = "wide"
)

immediate_table <- reshape(
  results[, c("Age", "m", "Annuity_Immediate")],
  idvar = "Age",
  timevar = "m",
  direction = "wide"
)

cat("\nAnnuity Due:\n")
print(due_table)

cat("\nAnnuity Immediate:\n")
print(immediate_table)
