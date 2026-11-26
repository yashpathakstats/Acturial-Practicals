# Practical 2
# Random number generation and plots for different distributions

set.seed(123)

# ---------------------------------------------------------
# 1. Poisson Distribution
# ---------------------------------------------------------

# Generate random numbers of size 25
poisson_sample = rpois(25, lambda = 3)

# Four possible parameter values
lambda_values = c(1, 2, 3, 5)

par(mfrow = c(2, 2))

for(lambda in lambda_values){
  
  x = 0:max(poisson_sample)
  
  # PMF
  y = dpois(x, lambda)
  
  plot(x, y,
       type = "h",
       xlab = "X",
       ylab = "PMF",
       main = paste("Poisson PMF, lambda =", lambda))
  
}


# ---------------------------------------------------------
# 2. Geometric Distribution
# ---------------------------------------------------------

# Generate random numbers of size 25
geometric_sample = rgeom(25, prob = 0.4)

# Four possible parameter values
p_values = c(0.2, 0.4, 0.6, 0.8)

par(mfrow = c(2, 2))

for(p in p_values){
  
  x = 0:max(geometric_sample)
  
  # PMF
  y = dgeom(x, prob = p)
  
  plot(x, y,
       type = "h",
       xlab = "X",
       ylab = "PMF",
       main = paste("Geometric PMF, p =", p))
  
}


# ---------------------------------------------------------
# 3. Log-normal Distribution
# ---------------------------------------------------------

# Generate random numbers of size 25
lognormal_sample = rlnorm(25, meanlog = 0, sdlog = 0.5)

# Four possible choices of parameters
meanlog_values = c(0, 0, 1, 1)
sdlog_values = c(0.25, 0.5, 0.5, 1)

par(mfrow = c(2, 2))

for(i in 1:4){
  
  x = seq(0.01, max(lognormal_sample) * 1.5, length.out = 500)
  
  # PDF
  y = dlnorm(x,
             meanlog = meanlog_values[i],
             sdlog = sdlog_values[i])
  
  plot(x, y,
       type = "l",
       xlab = "X",
       ylab = "PDF",
       main = paste("Log-normal PDF: meanlog =",
                    meanlog_values[i],
                    ", sdlog =",
                    sdlog_values[i]))
  
}


# ---------------------------------------------------------
# 4. Weibull Distribution
# ---------------------------------------------------------

# Generate random numbers of size 25
weibull_sample = rweibull(25, shape = 2, scale = 1)

# Four possible choices of parameters
shape_values = c(1, 2, 3, 5)
scale_values = c(1, 1, 1, 1)

par(mfrow = c(2, 2))

for(i in 1:4){
  
  x = seq(0.01, max(weibull_sample) * 1.5, length.out = 500)
  
  # PDF
  y = dweibull(x,
               shape = shape_values[i],
               scale = scale_values[i])
  
  plot(x, y,
       type = "l",
       xlab = "X",
       ylab = "PDF",
       main = paste("Weibull PDF: shape =",
                    shape_values[i],
                    ", scale =",
                    scale_values[i]))
  
}


# ---------------------------------------------------------
# Hazard Rate Functions
# ---------------------------------------------------------

# Poisson HRF
par(mfrow = c(2, 2))

for(lambda in lambda_values){
  
  x = 0:max(poisson_sample)
  
  f = dpois(x, lambda)
  S = 1 - ppois(x - 1, lambda)
  
  h = f / S
  
  plot(x, h,
       type = "h",
       xlab = "X",
       ylab = "HRF",
       main = paste("Poisson HRF, lambda =", lambda))
  
}


# Geometric HRF
par(mfrow = c(2, 2))

for(p in p_values){
  
  x = 0:max(geometric_sample)
  
  f = dgeom(x, p)
  S = pgeom(x - 1, p, lower.tail = FALSE)
  
  h = f / S
  
  plot(x, h,
       type = "h",
       xlab = "X",
       ylab = "HRF",
       main = paste("Geometric HRF, p =", p))
  
}


# Log-normal HRF
par(mfrow = c(2, 2))

for(i in 1:4){
  
  mu = meanlog_values[i]
  sigma = sdlog_values[i]
  
  x = seq(0.01, max(lognormal_sample) * 1.5,
          length.out = 500)
  
  f = dlnorm(x, meanlog = mu, sdlog = sigma)
  F = plnorm(x, meanlog = mu, sdlog = sigma)
  
  h = f / (1 - F)
  
  plot(x, h,
       type = "l",
       xlab = "X",
       ylab = "HRF",
       main = paste("Log-normal HRF: meanlog =",
                    mu,
                    ", sdlog =",
                    sigma))
  
}


# Weibull HRF
par(mfrow = c(2, 2))

for(i in 1:4){
  
  shape = shape_values[i]
  scale = scale_values[i]
  
  x = seq(0.01, max(weibull_sample) * 1.5,
          length.out = 500)
  
  # Weibull hazard rate
  h = (shape / scale) *
    (x / scale)^(shape - 1)
  
  plot(x, h,
       type = "l",
       xlab = "X",
       ylab = "HRF",
       main = paste("Weibull HRF: shape =",
                    shape,
                    ", scale =",
                    scale))
  
}