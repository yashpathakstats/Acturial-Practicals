
# ============================================================
# ACTUARIAL STATISTICS - PRACTICAL 13
# Continuous Insurance and Annuity Premiums
# Gompertz's Law of Mortality
# ============================================================

# ------------------------------------------------------------
# 1. Given information
# ------------------------------------------------------------

B <- 0.0001151
C <- 1.096
delta <- 0.05

Benefit <- 1000

# Upper limit for numerical integration
T_max <- 150

# ------------------------------------------------------------
# 2. Gompertz force of mortality
# ------------------------------------------------------------

mu <- function(x) {
  B * C^x
}

# ------------------------------------------------------------
# 3. Survival probability
#
# t_p_x = exp[-integral_0^t mu_(x+s) ds]
#
# Under Gompertz's law:
# t_p_x = exp[-B*C^x*(C^t - 1)/log(C)]
# ------------------------------------------------------------

survival <- function(x, t) {
  
  exp(
    -B * C^x * expm1(t * log(C)) / log(C)
  )
}

# ------------------------------------------------------------
# 4. Discount function
# ------------------------------------------------------------

discount <- function(t) {
  exp(-delta * t)
}

# ------------------------------------------------------------
# 5. EPV of continuous whole-life insurance
#
# Benefit is paid immediately at death.
#
# Abar_x = integral_0^infinity
#          exp(-delta*t) * t_p_x * mu_(x+t) dt
# ------------------------------------------------------------

whole_life_insurance <- function(x) {
  
  integrate(
    function(t) {
      
      log_survival <-
        -B * C^x * expm1(t * log(C)) / log(C)
      
      # Avoid numerical overflow in the mortality term
      log_integrand <-
        -delta * t +
        log_survival +
        log(B) +
        (x + t) * log(C)
      
      exp(log_integrand)
    },
    lower = 0,
    upper = T_max,
    rel.tol = 1e-9
  )$value
}

# ------------------------------------------------------------
# 6. EPV of n-year endowment insurance
#
# Death benefit during the term
# + maturity benefit if alive at time n
# ------------------------------------------------------------

endowment_insurance <- function(x, n) {
  
  death_benefit <- integrate(
    function(t) {
      
      log_survival <-
        -B * C^x * expm1(t * log(C)) / log(C)
      
      log_integrand <-
        -delta * t +
        log_survival +
        log(B) +
        (x + t) * log(C)
      
      exp(log_integrand)
    },
    lower = 0,
    upper = n,
    rel.tol = 1e-9
  )$value
  
  maturity_benefit <-
    exp(-delta * n) * survival(x, n)
  
  death_benefit + maturity_benefit
}

# ------------------------------------------------------------
# 7. EPV of continuous premiums
#
# Premiums are paid continuously while alive,
# but for at most m years.
#
# a_bar_(x:m) = integral_0^m
#               exp(-delta*t) * t_p_x dt
# ------------------------------------------------------------

premium_annuity <- function(x, m) {
  
  upper_limit <- min(m, T_max)
  
  integrate(
    function(t) {
      
      log_survival <-
        -B * C^x * expm1(t * log(C)) / log(C)
      
      exp(-delta * t + log_survival)
    },
    lower = 0,
    upper = upper_limit,
    rel.tol = 1e-9
  )$value
}

# ------------------------------------------------------------
# 8. Net premium for n-year endowment insurance
# ------------------------------------------------------------

endowment_premium <- function(x, n, premium_term = n) {
  
  EPV_benefit <-
    Benefit * endowment_insurance(x, n)
  
  EPV_premiums <-
    premium_annuity(x, premium_term)
  
  EPV_benefit / EPV_premiums
}

# ------------------------------------------------------------
# 9. Net premium for whole-life insurance
# ------------------------------------------------------------

whole_life_premium <- function(x, premium_term = Inf) {
  
  EPV_benefit <-
    Benefit * whole_life_insurance(x)
  
  EPV_premiums <-
    premium_annuity(x, premium_term)
  
  EPV_benefit / EPV_premiums
}

# ============================================================
# CASE 1:
# n-year endowment insurance
# n = 1, 2, ..., 10
# Ages 25 and 30
# Premiums paid for at most n years
# ============================================================

n_values <- 1:10
ages <- c(25, 30)

case1 <- expand.grid(
  Age = ages,
  Term = n_values
)

case1$Net_Premium <- mapply(
  function(x, n) {
    endowment_premium(x, n, premium_term = n)
  },
  case1$Age,
  case1$Term
)

case1$Net_Premium <- round(case1$Net_Premium, 4)

cat("\nCASE 1: n-year Endowment Insurance\n")
print(case1, row.names = FALSE)

# ============================================================
# CASE 2:
# 5-year endowment insurance
# Ages 25 and 30
# Premiums paid for at most 3 years
# ============================================================

case2 <- data.frame(
  Age = ages,
  Net_Premium = sapply(
    ages,
    function(x) {
      endowment_premium(
        x,
        n = 5,
        premium_term = 3
      )
    }
  )
)

case2$Net_Premium <- round(case2$Net_Premium, 4)

cat("\nCASE 2: 5-year Endowment, Premiums for 3 Years\n")
print(case2, row.names = FALSE)

# ============================================================
# CASE 3:
# Whole-life insurance
# Ages 25 and 30
# Premiums paid throughout whole life
# ============================================================

case3 <- data.frame(
  Age = ages,
  Net_Premium = sapply(
    ages,
    function(x) {
      whole_life_premium(
        x,
        premium_term = Inf
      )
    }
  )
)

case3$Net_Premium <- round(case3$Net_Premium, 4)

cat("\nCASE 3: Whole-Life Insurance\n")
print(case3, row.names = FALSE)

# ============================================================
# CASE 4:
# Whole-life insurance at age 25
# Premiums paid for at most 20 years
# ============================================================

case4 <- data.frame(
  Age = 25,
  Premium_Term = 20,
  Net_Premium = whole_life_premium(
    x = 25,
    premium_term = 20
  )
)

case4$Net_Premium <- round(case4$Net_Premium, 4)

cat("\nCASE 4: Whole-Life Insurance, 20-year Premium Term\n")
print(case4, row.names = FALSE)

# ============================================================
# CASE 5:
# 30-year deferred whole-life annuity
# Age 30
# Premiums paid for at most 30 years
# ============================================================

deferred_annuity_EPV <- function(x, deferment) {
  
  integrate(
    function(t) {
      
      log_survival <-
        -B * C^x * expm1(t * log(C)) / log(C)
      
      exp(-delta * t + log_survival)
    },
    lower = deferment,
    upper = T_max,
    rel.tol = 1e-9
  )$value
}

case5 <- data.frame(
  Age = 30,
  Deferment = 30,
  Premium_Term = 30,
  Net_Premium =
    Benefit * deferred_annuity_EPV(30, 30) /
    premium_annuity(30, 30)
)

case5$Net_Premium <- round(case5$Net_Premium, 4)

cat("\nCASE 5: 30-year Deferred Whole-Life Annuity\n")
print(case5, row.names = FALSE)

# ============================================================
# FINAL SUMMARY
# ============================================================

cat("\n============================================\n")
cat("SUMMARY OF ALL FIVE CASES\n")
cat("============================================\n")

cat("\nCase 1: n-year Endowment Insurance\n")
print(case1, row.names = FALSE)

cat("\nCase 2: 5-year Endowment, 3-year Premium Term\n")
print(case2, row.names = FALSE)

cat("\nCase 3: Whole-Life Insurance\n")
print(case3, row.names = FALSE)

cat("\nCase 4: Whole-Life Insurance, 20-year Premium Term\n")
print(case4, row.names = FALSE)

cat("\nCase 5: 30-year Deferred Whole-Life Annuity\n")
print(case5, row.names = FALSE)
