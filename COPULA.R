library(readxl)
library(FinTS)
library(tseries)
library(forecast)
library(FinTS)

setwd("C:/Users/Krishna/Desktop")

data <- read_excel("NIFTY50_NIFTYBANK_Aligned.xlsx")

nifty <- na.omit(data$NIFTY50_Aligned_Log_Return)

bank <- na.omit(data$NIFTYBANK_Aligned_Log_Return)
# NIFTY 50
ArchTest(nifty, lags = 10)

# NIFTY Bank
ArchTest(bank, lags = 10)
par(mfrow = c(2, 2))

acf(nifty, main = "NIFTY 50 - ACF")
pacf(nifty, main = "NIFTY 50 - PACF")

acf(bank, main = "NIFTY Bank - ACF")
pacf(bank, main = "NIFTY Bank - PACF")

par(mfrow = c(1, 1))
model_nifty <- auto.arima(
  nifty,
  d = 0,
  seasonal = FALSE,
  ic = "aicc",
  stepwise = FALSE,
  approximation = FALSE
)

model_bank <- auto.arima(
  bank,
  d = 0,
  seasonal = FALSE,
  ic = "aicc",
  stepwise = FALSE,
  approximation = FALSE
)

summary(model_nifty)
summary(model_bank)
# Extract AR and MA orders for NIFTY 50
p_nifty <- arimaorder(model_nifty)["p"]
q_nifty <- arimaorder(model_nifty)["q"]

# Extract AR and MA orders for NIFTY Bank
p_bank <- arimaorder(model_bank)["p"]
q_bank <- arimaorder(model_bank)["q"]
res_nifty<-residuals(model_nifty)
res_bank<-residuals(model_bank)

# Ljung-Box test on NIFTY 50 residuals
Box.test(
  res_nifty,
  lag = 20,
  type = "Ljung-Box",
  fitdf = p_nifty + q_nifty
)

# Ljung-Box test on NIFTY Bank residuals
Box.test(
  res_bank,
  lag = 20,
  type = "Ljung-Box",
  fitdf = p_bank + q_bank
)
ArchTest(res_nifty, lags = 10)
ArchTest(res_bank, lags = 10)
par(mfrow = c(2,2))

acf(res_nifty, lag.max = 30,
    main = "NIFTY 50 - ARMA Residual ACF")

pacf(res_nifty, lag.max = 30,
     main = "NIFTY 50 - ARMA Residual PACF")

acf(res_bank, lag.max = 30,
    main = "NIFTY Bank - ARMA Residual ACF")

pacf(res_bank, lag.max = 30,
     main = "NIFTY Bank - ARMA Residual PACF")

par(mfrow = c(1,1))




install.packages("tseries")
library(tseries)
# NIFTY 50 residuals
bds_nifty <- bds.test(res_nifty)

# NIFTY Bank residuals
bds_bank <- bds.test(res_bank)

bds_nifty
bds_bank
install.packages("rugarch")
library(rugarch)
spec_nifty <- ugarchspec(
  variance.model = list(
    model = "sGARCH",
    garchOrder = c(1,1)
  ),
  
  mean.model = list(
    armaOrder = c(2,3),
    include.mean = TRUE
  ),
  
  distribution.model = "std"
)
fit_nifty <- ugarchfit(
  spec = spec_nifty,
  data = nifty,
  solver = "hybrid"
)

show(fit_nifty)
spec_bank <- ugarchspec(
  variance.model = list(
    model = "sGARCH",
    garchOrder = c(1,1)
  ),
  
  mean.model = list(
    armaOrder = c(2,0),
    include.mean = TRUE
  ),
  
  distribution.model = "std"
)
fit_bank <- ugarchfit(
  spec = spec_bank,
  data = bank,
  solver = "hybrid"
)

show(fit_bank)
spec_egarch <- ugarchspec(
  variance.model = list(
    model = "eGARCH",
    garchOrder = c(2,1)
  ),
  mean.model = list(
    armaOrder = c(2,3),
    include.mean = TRUE
  ),
  distribution.model = "std"
)

fit_egarch <- ugarchfit(
  spec = spec_egarch,
  data = nifty,
  solver = "hybrid"
)

show(fit_egarch)
z <- residuals(fit_egarch, standardize = TRUE)

Box.test(z, lag = 10, type = "Ljung-Box")
Box.test(z^2, lag = 10, type = "Ljung-Box")
library(FinTS)

ArchTest(z, lags = 10)
Box.test(z, lag = 10,
         type = "Ljung-Box", fitdf = 5)

Box.test(z, lag = 15,
         type = "Ljung-Box", fitdf = 5)

Box.test(z, lag = 20,
         type = "Ljung-Box", fitdf = 5)
Box.test(z^2, lag = 10,
         type = "Ljung-Box", fitdf = 0)

Box.test(z^2, lag = 15,
         type = "Ljung-Box", fitdf = 0)


Box.test(z^2, lag = 20,
         type = "Ljung-Box", fitdf = 0)
par(mfrow = c(2,2))

acf(z, lag.max = 30)
pacf(z, lag.max = 30)

acf(z^2, lag.max = 30)
pacf(z^2, lag.max = 30)
par(mfrow = c(2,2))
z<-as.numeric(z)
acf(z, lag.max = 30, main = "ACF of z")
pacf(z, lag.max = 30, main = "PACF of z")

acf(z^2, lag.max = 30, main = "ACF of z squared")
pacf(z^2, lag.max = 30, main = "PACF of z squared")

par(mfrow = c(1,1))
library(rugarch)

distributions <- c("std", "sstd", "ged")

results <- data.frame()

for (d in distributions) {
  
  spec <- ugarchspec(
    variance.model = list(
      model = "eGARCH",
      garchOrder = c(2,1)
    ),
    mean.model = list(
      armaOrder = c(2,3)
    ),
    distribution.model = d
  )
  
  fit <- ugarchfit(
    spec = spec,
    data = nifty,
    solver = "hybrid"
  )
  
  ic <- infocriteria(fit)
  
  results <- rbind(results, data.frame(
    Distribution = d,
    AIC = ic[1],
    BIC = ic[2],
    LogLikelihood = likelihood(fit)
  ))
}

results[order(results$BIC), ]

par(mfrow = c(1,1))

spec_sstd <- ugarchspec(
  variance.model = list(
    model = "eGARCH",
    garchOrder = c(2,1)
  ),
  mean.model = list(
    armaOrder = c(2,3)
  ),
  distribution.model = "sstd"
)

fit_sstd <- ugarchfit(
  spec = spec_sstd,
  data = nifty,
  solver = "hybrid"
)
show(fit_sstd)
spec_garch21 <- ugarchspec(
  variance.model = list(
    model = "sGARCH",
    garchOrder = c(2,1)
  ),
  mean.model = list(
    armaOrder = c(2,3),
    include.mean = TRUE
  ),
  distribution.model = "std"
)

fit_garch21 <- ugarchfit(
  spec = spec_garch21,
  data = nifty,
  solver = "hybrid"
)
models <- c("sGARCH", "gjrGARCH", "eGARCH")

orders <- list(
  c(1,1), c(2,1),
  c(1,2), c(2,2)
)

results <- data.frame()

for (m in models) {
  for (o in orders) {
    
    spec <- ugarchspec(
      variance.model = list(
        model = m,
        garchOrder = o
      ),
      mean.model = list(armaOrder = c(2,0)),
      distribution.model = "std"
    )
    
    fit <- try(ugarchfit(
      spec = spec,
      data = bank,
      solver = "hybrid"
    ))
    
    if (!inherits(fit, "try-error") &&
        fit@fit$convergence == 0) {
      
      ic <- infocriteria(fit)
      
      results <- rbind(results, data.frame(
        Model = m,
        Order = paste(o, collapse = ","),
        AIC = ic[1],
        BIC = ic[2]
      ))
    }
  }
}

results[order(results$BIC), ]
spec_bank_12 <- ugarchspec(
  variance.model = list(
    model = "eGARCH",
    garchOrder = c(1,2)
  ),
  mean.model = list(
    armaOrder = c(2,0),
    include.mean = TRUE
  ),
  distribution.model = "std"
)

fit_bank_12 <- ugarchfit(
  spec = spec_bank_12,
  data = bank,
  solver = "hybrid"
)

show(fit_bank_12)
spec_bank_21 <- ugarchspec(
  variance.model = list(
    model = "eGARCH",
    garchOrder = c(2,1)
  ),
  mean.model = list(
    armaOrder = c(2,0),
    include.mean = TRUE
  ),
  distribution.model = "std"
)

fit_bank_21 <- ugarchfit(
  spec = spec_bank_21,
  data = bank,
  solver = "hybrid"
)

# Extract standardised residuals
z_bank <- residuals(fit_bank_12, standardize = TRUE)
z_nifty<-residuals(fit_sstd,standardize=TRUE)
# Remove missing observations
z_bank <- na.omit(z_bank)

# Test standardised residuals
for (m in c(5, 10, 14)) {
  print(Box.test(
    z_nifty,
    lag = m,
    type = "Ljung-Box",
    fitdf = 5
  ))
}
Box.test(
  z_nifty,
  lag = 20,
  type = "Ljung-Box",
  fitdf = 5
)
acf(z_nifty)

# Test squared standardised residuals
for (m in c(5, 10, 14)) {
  print(Box.test(
    z_bank^2,
    lag = m,
    type = "Ljung-Box",
    fitdf = 0
  ))
}


par(mfrow = c(2,2))
zb<-as.numeric(z_bank)
acf(zb, lag.max = 30, main = "ACF of z")
pacf(zb, lag.max = 30, main = "PACF of z")

acf(zb^2, lag.max = 30, main = "ACF of z squared")
pacf(zb^2, lag.max = 30, main = "PACF of z squared")

z_nifty <- residuals(fit_sstd, standardize = TRUE)

z_bank <- residuals(fit_bank_12, standardize = TRUE)
length(z_nifty)
length(z_bank)

sum(is.na(z_nifty))
sum(is.na(z_bank))
summary(as.numeric(z_nifty))
summary(as.numeric(z_bank))

nu_nifty<-coef(fit_sstd)["shape"]
xi_nifty<-coef(fit_sstd)["skew"]
nu_bank<-coef(fit_bank_12)["shape"]
residual_data <- data.frame(
  Date = index(z_nifty),
  NIFTY50 = as.numeric(z_nifty),
  NIFTYBANK = as.numeric(z_bank)
)
library(rugarch)
u <- pdist(
  "sstd",
  q = residual_data$NIFTY50,
  mu = 0,
  sigma = 1,
  shape = nu_nifty,
  skew = xi_nifty
)

v <- pdist(
  "std",
  q = residual_data$NIFTYBANK,
  mu = 0,
  sigma = 1,
  shape = nu_bank
)
pit_data <- data.frame(
  Date = residual_data$Date,
  U = as.numeric(u),
  V = as.numeric(v)
)
summary(pit_data$U)
summary(pit_data$V)

range(pit_data$U)
range(pit_data$V)
par(mfrow = c(1, 2))

hist(pit_data$U,
     breaks = 20,
     probability = TRUE,
     main = "NIFTY 50 PIT",
     xlab = "U")

hist(pit_data$V,
     breaks = 20,
     probability = TRUE,
     main = "NIFTY Bank PIT",
     xlab = "V")

ks.test(pit_data$U, "punif", 0, 1)

ks.test(pit_data$V, "punif", 0, 1)


acf(pit_data$U, lag.max = 30,
    main = "ACF of NIFTY 50 PIT")


acf(pit_data$V, lag.max = 30,
    main = "ACF of NIFTY Bank PIT")
Box.test(pit_data$U, lag = 10,
         type = "Ljung-Box")

Box.test(pit_data$U, lag = 20,
         type = "Ljung-Box")

Box.test(pit_data$V, lag = 10,
         type = "Ljung-Box")

Box.test(pit_data$V, lag = 20,
         type = "Ljung-Box")
install.packages("copula")
install.packages("gsl")
library(gsl)
library(copula)
U <- pit_data$U
V <- pit_data$V

copula_data <- cbind(U, V)

head(copula_data)

install.packages(
  "https://cran.r-project.org/bin/windows/contrib/4.4/gsl_2.1-8.zip",
  repos = NULL,
  type = "win.binary"
)
gaussian_copula <- normalCopula(
  param = 0.5,
  dim = 2,
  dispstr = "un"
)
fit_gaussian <- fitCopula(
  gaussian_copula,
  data = copula_data,
  method = "ml"
)

summary(fit_gaussian)
t_copula <- tCopula(
  param = 0.8,
  dim = 2,
  dispstr = "un",
  df = 5,
  df.fixed = FALSE
)
fit_t <- fitCopula(
  t_copula,
  data = copula_data,
  method = "ml"
)

summary(fit_t)
rho_t <- coef(fit_t)["rho.1"]
nu_t <- coef(fit_t)["df"]

lambda_t <- 2 * pt(
  -sqrt((nu_t + 1) * (1 - rho_t) / (1 + rho_t)),
  df = nu_t + 1
)

lambda_t
rho_t <- coef(fit_t)["rho.1"]
nu_t <- coef(fit_t)["df"]

rho_t
nu_t
fitted_t_copula <- tCopula(
  param = as.numeric(rho_t),
  dim = 2,
  dispstr = "un",
  df = as.numeric(nu_t),
  df.fixed = TRUE
)

clayton_copula <- claytonCopula(
  param = 2,
  dim = 2
)
fit_clayton <- fitCopula(
  clayton_copula,
  data = copula_data,
  method = "ml"
)

summary(fit_clayton)
gumbel_copula <- gumbelCopula(
  param = 2,
  dim = 2
)
fit_gumbel <- fitCopula(
  gumbel_copula,
  data = copula_data,
  method = "ml"
)

summary(fit_gumbel)
AIC(fit_gaussian)
AIC(fit_t)
AIC(fit_clayton)
AIC(fit_gumbel)

BIC(fit_gaussian)
BIC(fit_t)
BIC(fit_clayton)
BIC(fit_gumbel)
# Extract estimated parameters

rho_gaussian <- as.numeric(coef(fit_gaussian)["rho.1"])

rho_t <- as.numeric(coef(fit_t)["rho.1"])

theta_clayton <- as.numeric(coef(fit_clayton)[1])

theta_gumbel <- as.numeric(coef(fit_gumbel)[1])


# Calculate Kendall's tau

tau_gaussian <- (2 / pi) * asin(rho_gaussian)

tau_t <- (2 / pi) * asin(rho_t)

tau_clayton <- theta_clayton / (theta_clayton + 2)

tau_gumbel <- 1 - (1 / theta_gumbel)


# Create comparison table

kendall_comparison <- data.frame(
  Copula = c("Gaussian", "Student-t", "Clayton", "Gumbel"),
  Kendall_Tau = c(
    tau_gaussian,
    tau_t,
    tau_clayton,
    tau_gumbel
  )
)

kendall_comparison
# Gaussian
lambda_L_gaussian <- 0
lambda_U_gaussian <- 0

# Student-t
nu_t <- as.numeric(coef(fit_t)["df"])
rho_t <- as.numeric(coef(fit_t)["rho.1"])

x_t <- -sqrt(
  (nu_t + 1) * (1 - rho_t) / (1 + rho_t)
)

lambda_L_t <- 2 * pt(x_t, df = nu_t + 1)
lambda_U_t <- lambda_L_t

# Clayton
theta_clayton <- as.numeric(coef(fit_clayton)[1])

lambda_L_clayton <- 2^(-1 / theta_clayton)
lambda_U_clayton <- 0

# Gumbel
theta_gumbel <- as.numeric(coef(fit_gumbel)[1])

lambda_L_gumbel <- 0
lambda_U_gumbel <- 2 - 2^(1 / theta_gumbel)

# Comparison table
tail_comparison <- data.frame(
  Copula = c("Gaussian", "Student-t", "Clayton", "Gumbel"),
  Lower_Tail = c(
    lambda_L_gaussian,
    lambda_L_t,
    lambda_L_clayton,
    lambda_L_gumbel
  ),
  Upper_Tail = c(
    lambda_U_gaussian,
    lambda_U_t,
    lambda_U_clayton,
    lambda_U_gumbel
  )
)

tail_comparison
thresholds <- c(0.01, 0.025, 0.05)

empirical_joint <- sapply(thresholds, function(q) {
  mean(pit_data$U <= q & pit_data$V <= q)
})

data.frame(
  Threshold = thresholds,
  Empirical_Joint_Probability = empirical_joint
)
thresholds <- c(0.01, 0.025, 0.05)

joint_gaussian <- sapply(thresholds, function(q) {
  pCopula(c(q, q), fit_gaussian@copula)
})

joint_clayton <- sapply(thresholds, function(q) {
  pCopula(c(q, q), fit_clayton@copula)
})

joint_gumbel <- sapply(thresholds, function(q) {
  pCopula(c(q, q), fit_gumbel@copula)
})
comparison <- data.frame(
  Threshold = c(0.01, 0.025, 0.05),
  
  Empirical = c(
    0.006652228,
    0.015315594,
    0.030012376
  ),
  
  Gaussian = joint_gaussian,
  
  Student_t = c(
    0.005216845530174996,
    0.013704542482365746,
    0.02886171152025681
  ),
  
  Clayton = joint_clayton,
  
  Gumbel = joint_gumbel
)

comparison
errors <- data.frame(
  Threshold = comparison$Threshold,
  
  Gaussian = abs(
    comparison$Empirical - comparison$Gaussian
  ),
  
  Student_t = abs(
    comparison$Empirical - comparison$Student_t
  ),
  
  Clayton = abs(
    comparison$Empirical - comparison$Clayton
  ),
  
  Gumbel = abs(
    comparison$Empirical - comparison$Gumbel
  )
)

errors
MAE <- colMeans(errors[, -1])

MAE
pit_matrix <- as.matrix(pit_data[, c("U", "V")])

n <- nrow(pit_matrix)

n
conditional_comparison <- data.frame(
  Threshold = thresholds,
  
  Gaussian = joint_gaussian / thresholds,
  
  Student_t = c(
    0.005216845530174996,
    0.013704542482365746,
    0.02886171152025681
  ) / thresholds,
  
  Clayton = joint_clayton / thresholds,
  
  Gumbel = joint_gumbel / thresholds
)

conditional_comparison
empirical_conditional <- empirical_joint / thresholds

empirical_conditional
asymmetric_thresholds <- list(
  c(0.01, 0.05),
  c(0.025, 0.05),
  c(0.05, 0.01)
)

joint_gaussian_asym <- sapply(
  asymmetric_thresholds,
  function(q) pCopula(q, fit_gaussian@copula)
)

joint_clayton_asym <- sapply(
  asymmetric_thresholds,
  function(q) pCopula(q, fit_clayton@copula)
)

joint_gumbel_asym <- sapply(
  asymmetric_thresholds,
  function(q) pCopula(q, fit_gumbel@copula)
)

joint_gaussian_asym
joint_clayton_asym
joint_gumbel_asym
empirical_asym <- sapply(
  asymmetric_thresholds,
  function(q) {
    sum(pit_data$U <= q[1] &
          pit_data$V <= q[2]) / nrow(pit_data)
  }
)

empirical_asym
joint_t_asym <- c(
  0.008667213287838765,
  0.01844141911087082,
  0.008667213287838765
)
mse_asymmetric <- c(
  Gaussian = mean((joint_gaussian_asym - empirical_asym)^2),
  
  Student_t = mean((as.numeric(joint_t_asym) - empirical_asym)^2),
  
  Clayton = mean((joint_clayton_asym - empirical_asym)^2),
  
  Gumbel = mean((joint_gumbel_asym - empirical_asym)^2)
)

mse_asymmetric
joint_t = c(
  0.005216845530174996,
  0.013704542482365746,
  0.02886171152025681
)
mse_symmetric <- c(
  Gaussian = mean((joint_gaussian - empirical_joint)^2),
  Student_t = mean((joint_t - empirical_joint)^2),
  Clayton = mean((joint_clayton - empirical_joint)^2),
  Gumbel = mean((joint_gumbel - empirical_joint)^2)
)

mse_symmetric
copula_summary <- data.frame(
  Copula = c("Gaussian", "Student-t", "Clayton", "Gumbel"),
  
  Parameter_1 = c(0.8165, 0.8229, 3.255, 2.413),
  
  Parameter_2 = c(NA, 5.2371, NA, NA),
  
  AIC = c(
    -7096.201,
    -7433.789,
    -5640.250,
    -6643.008
  ),
  
  BIC = c(
    -7089.427,
    -7420.241,
    -5633.476,
    -6636.234
  ),
  
  Kendall_Tau = c(
    0.6082,
    0.6153,
    0.6194,
    0.5856
  ),
  
  Lower_Tail = c(
    0,
    0.4648,
    0.8082,
    0
  ),
  
  Upper_Tail = c(
    0,
    0.4648,
    0,
    0.6673
  )
)

copula_summary
symmetric_results <- data.frame(
  Threshold = c("1%", "2.5%", "5%"),
  
  Empirical = c(
    0.006652,
    0.015316,
    0.030012
  ),
  
  Gaussian = c(
    0.003993,
    0.011504,
    0.025756
  ),
  
  Student_t = c(
    0.005217,
    0.013705,
    0.028862
  ),
  
  Clayton = c(
    0.008082,
    0.020205,
    0.040410
  ),
  
  Gumbel = c(
    0.002161,
    0.007327,
    0.018454
  )
)

symmetric_results
asymmetric_results <- data.frame(
  Threshold_NIFTY50 = c("1%", "2.5%", "5%"),
  
  Threshold_NIFTYBANK = c("5%", "5%", "1%"),
  
  Empirical = c(
    0.009437,
    0.019028,
    0.010365
  ),
  
  Gaussian = c(
    0.008003,
    0.016379,
    0.008003
  ),
  
  Student_t = c(
    0.008667,
    0.018441,
    0.008667
  ),
  
  Clayton = c(
    0.009984,
    0.024246,
    0.009984
  ),
  
  Gumbel = c(
    0.005398,
    0.011243,
    0.005398
  )
)

asymmetric_results
error_comparison <- data.frame(
  Copula = c("Gaussian", "Student-t", "Clayton", "Gumbel"),
 
  
  Symmetric_MSE = as.numeric(mse_symmetric),
  
  Asymmetric_MSE = as.numeric(mse_asymmetric)
)

error_comparison


grid <- seq(0.01, 0.99, length.out = 50)

empirical_grid <- outer(
  grid, grid,
  Vectorize(function(u, v) {
    mean(copula_data[,1] <= u &
           copula_data[,2] <= v)
  })
)

contour(
  grid, grid, empirical_grid,
  xlab = "NIFTY 50 (U)",
  ylab = "NIFTY Bank (V)",
  main = "Empirical Copula Contour Plot",
  nlevels = 15
)
par(mfrow=c(2,2))
gaussian_grid <- outer(
  grid, grid,
  Vectorize(function(u, v) {
    pCopula(c(u, v), fit_gaussian@copula)
  })
)



clayton_grid <- outer(
  grid, grid,
  Vectorize(function(u, v) {
    pCopula(c(u, v), fit_clayton@copula)
  })
)

gumbel_grid <- outer(
  grid, grid,
  Vectorize(function(u, v) {
    pCopula(c(u, v), fit_gumbel@copula)
  })
)

par(mfrow = c(1, 3))

contour(
  grid, grid, gaussian_grid,
  levels = seq(0.05, 0.95, by = 0.10),
  xlab = "NIFTY 50 (U)",
  ylab = "NIFTY Bank (V)",
  main = "Gaussian Copula"
)

contour(
  grid, grid, clayton_grid,
  levels = seq(0.05, 0.95, by = 0.10),
  xlab = "NIFTY 50 (U)",
  ylab = "NIFTY Bank (V)",
  main = "Clayton Copula"
)

contour(
  grid, grid, gumbel_grid,
  levels = seq(0.05, 0.95, by = 0.10),
  xlab = "NIFTY 50 (U)",
  ylab = "NIFTY Bank (V)",
  main = "Gumbel Copula"
)

par(mfrow = c(1, 1))

n <- nrow(residual_data)

train_size <- floor(0.80 * n)

train_data <- residual_data[1:train_size, ]

test_data <- residual_data[(train_size + 1):n, ]

nrow(train_data)
nrow(test_data)

range(train_data$Date)
range(test_data$Date)

library(rugarch)

# NIFTY 50 marginal model
spec_nifty_train <- ugarchspec(
  mean.model = list(armaOrder = c(2,3), include.mean = TRUE),
  variance.model = list(model = "eGARCH", garchOrder = c(2,1)),
  distribution.model = "sstd"
)

fit_nifty_train <- ugarchfit(
  spec = spec_nifty_train,
  data = train_data$NIFTY50,
  solver = "hybrid"
)


# NIFTY Bank marginal model
spec_bank_train <- ugarchspec(
  mean.model = list(armaOrder = c(2,0), include.mean = TRUE),
  variance.model = list(model = "eGARCH", garchOrder = c(1,2)),
  distribution.model = "std"
)

fit_bank_train <- ugarchfit(
  spec = spec_bank_train,
  data = train_data$NIFTYBANK,
  solver = "hybrid"
)



show(fit_nifty_train)
show(fit_bank_train)
z_nifty_train <- residuals(
  fit_nifty_train,
  standardize = TRUE
)

z_bank_train <- residuals(
  fit_bank_train,
  standardize = TRUE
)
train_residuals <- data.frame(
  Date = train_data$Date,
  NIFTY50 = as.numeric(z_nifty_train),
  NIFTYBANK = as.numeric(z_bank_train)
)

head(train_residuals)
summary(train_residuals)


nu_nifty_train <- coef(fit_nifty_train)["shape"]
xi_nifty_train <- coef(fit_nifty_train)["skew"]

nu_bank_train <- coef(fit_bank_train)["shape"]
u_train <- pdist(
  "sstd",
  q = train_residuals$NIFTY50,
  mu = 0,
  sigma = 1,
  shape = nu_nifty_train,
  skew = xi_nifty_train
)

v_train <- pdist(
  "std",
  q = train_residuals$NIFTYBANK,
  mu = 0,
  sigma = 1,
  shape = nu_bank_train
)
copula_train <- cbind(
  U = as.numeric(u_train),
  V = as.numeric(v_train)
)
library(copula)
# Gaussian copula
fit_gaussian_train <- fitCopula(
  normalCopula(dim = 2),
  data = copula_train,
  method = "ml"
)

# Student-t copula
fit_t_train <- fitCopula(
  tCopula(dim = 2, df = 5, df.fixed = FALSE),
  data = copula_train,
  method = "ml"
)

# Clayton copula
fit_clayton_train <- fitCopula(
  claytonCopula(dim = 2),
  data = copula_train,
  method = "ml"
)

# Gumbel copula
fit_gumbel_train <- fitCopula(
  gumbelCopula(dim = 2),
  data = copula_train,
  method = "ml"
)



summary(fit_gaussian_train)
summary(fit_t_train)
summary(fit_clayton_train)
summary(fit_gumbel_train)

# Total observations
n <- nrow(data)-1

# 80:20 split
train_size <- floor(0.80 * n)

train_data <- data[1:train_size, ]

test_data <- data[(train_size + 1):n, ]

# Check sample sizes
nrow(train_data)
nrow(test_data)

# Check dates
range(train_data$Date)
range(test_data$Date)
names(data)
head(data)
library(rugarch)
data<-as.data.frame(data)
# NIFTY 50: ARMA(2,3), eGARCH(2,1), Skewed Student-t

spec_nifty_train <- ugarchspec(
  mean.model = list(
    armaOrder = c(2,3),
    include.mean = TRUE
  ),
  variance.model = list(
    model = "eGARCH",
    garchOrder = c(2,1)
  ),
  distribution.model = "sstd"
)


# NIFTY Bank: AR(2), eGARCH(1,2), Student-t

spec_bank_train <- ugarchspec(
  mean.model = list(
    armaOrder = c(2,0),
    include.mean = TRUE
  ),
  variance.model = list(
    model = "eGARCH",
    garchOrder = c(1,2)
  ),
  distribution.model = "std"
)
fit_nifty_train <- ugarchfit(
  spec = spec_nifty_train,
  data = data$NIFTY50_Aligned_Log_Return[-1],
  out.sample = n_test,
  solver = "hybrid"
)


fit_bank_train <- ugarchfit(
  spec = spec_bank_train,
  data = data$NIFTYBANK_Aligned_Log_Return[-1],
  out.sample = n_test,
  solver = "hybrid"
)
show(fit_nifty_train)
show(fit_bank_train)
# Number of test observations
n_test <- nrow(test_data)

# NIFTY 50 forecasts
forecast_nifty <- ugarchforecast(
  fit_nifty_train,
  n.ahead = 1,
  n.roll = n_test - 1
)

# NIFTY Bank forecasts
forecast_bank <- ugarchforecast(
  fit_bank_train,
  n.ahead = 1,
  n.roll = n_test - 1
)
# NIFTY 50
mu_nifty_test <- as.numeric(fitted(forecast_nifty))
sigma_nifty_test <- as.numeric(sigma(forecast_nifty))

# NIFTY Bank
mu_bank_test <- as.numeric(fitted(forecast_bank))
sigma_bank_test <- as.numeric(sigma(forecast_bank))
length(mu_nifty_test)
length(sigma_nifty_test)

length(mu_bank_test)
length(sigma_bank_test)
# NIFTY 50
z_nifty_test <- (
  test_data$NIFTY50_Aligned_Log_Return -
    mu_nifty_test
) / sigma_nifty_test


# NIFTY Bank
z_bank_test <- (
  test_data$NIFTYBANK_Aligned_Log_Return -
    mu_bank_test
) / sigma_bank_test

test_residuals <- data.frame(
  Date = test_data$Date,
  NIFTY50 = as.numeric(z_nifty_test),
  NIFTYBANK = as.numeric(z_bank_test)
)
head(test_residuals)

summary(test_residuals)

# Check for missing or infinite values
sum(!is.finite(test_residuals$NIFTY50))
sum(!is.finite(test_residuals$NIFTYBANK))
# Extract distribution parameters
nu_nifty_train <- coef(fit_nifty_train)["shape"]
xi_nifty_train <- coef(fit_nifty_train)["skew"]

nu_bank_train <- coef(fit_bank_train)["shape"]

# NIFTY 50: Skewed Student-t PIT
u_train <- pdist(
  "sstd",
  q = train_residuals$NIFTY50,
  mu = 0,
  sigma = 1,
  shape = nu_nifty_train,
  skew = xi_nifty_train
)

# NIFTY Bank: Standard Student-t PIT
v_train <- pdist(
  "std",
  q = train_residuals$NIFTYBANK,
  mu = 0,
  sigma = 1,
  shape = nu_bank_train
)

# Training copula dataset
copula_train <- cbind(
  U = as.numeric(u_train),
  V = as.numeric(v_train)
)

summary(copula_train)

# NIFTY 50: Skewed Student-t PIT
u_test <- pdist(
  "sstd",
  q = test_residuals$NIFTY50,
  mu = 0,
  sigma = 1,
  shape = nu_nifty_train,
  skew = xi_nifty_train
)

# NIFTY Bank: Standard Student-t PIT
v_test <- pdist(
  "std",
  q = test_residuals$NIFTYBANK,
  mu = 0,
  sigma = 1,
  shape = nu_bank_train
)

# Testing copula dataset
copula_test <- cbind(
  U = as.numeric(u_test),
  V = as.numeric(v_test)
)

summary(copula_test)

# Check validity
stopifnot(all(is.finite(copula_train)))
stopifnot(all(is.finite(copula_test)))

stopifnot(all(copula_train > 0 & copula_train < 1))
stopifnot(all(copula_test > 0 & copula_test < 1))
# Gaussian copula
fit_gaussian_train <- fitCopula(
  normalCopula(dim = 2),
  data = copula_train,
  method = "ml"
)

# Student-t copula
fit_t_train <- fitCopula(
  tCopula(
    dim = 2,
    df = 5,
    df.fixed = FALSE
  ),
  data = copula_train,
  method = "ml"
)

# Clayton copula
fit_clayton_train <- fitCopula(
  claytonCopula(dim = 2),
  data = copula_train,
  method = "ml"
)

# Gumbel copula
fit_gumbel_train <- fitCopula(
  gumbelCopula(dim = 2),
  data = copula_train,
  method = "ml"
)

# Examine estimates
summary(fit_gaussian_train)
summary(fit_t_train)
summary(fit_clayton_train)
summary(fit_gumbel_train)

# Total observations
data<-data[-1,]
n <- nrow(data)

# 80:20 chronological split
train_size <- floor(0.80 * n)
n_test <- n - train_size

# Training sample
train_data <- data[1:train_size, ]

# Testing sample
test_data <- data[(train_size + 1):n, ]

library(rugarch)

# NIFTY 50
spec_nifty_train <- ugarchspec(
  mean.model = list(
    armaOrder = c(2,3),
    include.mean = TRUE
  ),
  variance.model = list(
    model = "eGARCH",
    garchOrder = c(2,1)
  ),
  distribution.model = "sstd"
)

# NIFTY Bank
spec_bank_train <- ugarchspec(
  mean.model = list(
    armaOrder = c(2,0),
    include.mean = TRUE
  ),
  variance.model = list(
    model = "eGARCH",
    garchOrder = c(1,2)
  ),
  distribution.model = "std"
)



# Original return series
nifty_returns <- as.numeric(
  data$NIFTY50_Aligned_Log_Return
)

bank_returns <- as.numeric(
  data$NIFTYBANK_Aligned_Log_Return
)

# NIFTY 50
fit_nifty_train <- ugarchfit(
  spec = spec_nifty_train,
  data = nifty_returns,
  out.sample = n_test,
  solver = "hybrid"
)

# NIFTY Bank
fit_bank_train <- ugarchfit(
  spec = spec_bank_train,
  data = bank_returns,
  out.sample = n_test,
  solver = "hybrid"
)
show(fit_nifty_train)
z_nifty_train <- residuals(
  fit_nifty_train,
  standardize = TRUE
)

z_bank_train <- residuals(
  fit_bank_train,
  standardize = TRUE
)

# Retain training observations only
z_nifty_train <- as.numeric(
  z_nifty_train[1:train_size]
)

z_bank_train <- as.numeric(
  z_bank_train[1:train_size]
)

# Combine residuals
train_residuals <- data.frame(
  Date = train_data$Date,
  NIFTY50 = z_nifty_train,
  NIFTYBANK = z_bank_train
)
summary(train_residuals)

# NIFTY 50
forecast_nifty <- ugarchforecast(
  fit_nifty_train,
  n.ahead = 1,
  n.roll = n_test - 1
)

# NIFTY Bank
forecast_bank <- ugarchforecast(
  fit_bank_train,
  n.ahead = 1,
  n.roll = n_test - 1
)

mu_nifty_test <- as.numeric(
  fitted(forecast_nifty)
)

sigma_nifty_test <- as.numeric(
  sigma(forecast_nifty)
)

mu_bank_test <- as.numeric(
  fitted(forecast_bank)
)

sigma_bank_test <- as.numeric(
  sigma(forecast_bank)
)

length(mu_nifty_test)
length(sigma_nifty_test)

length(mu_bank_test)
length(sigma_bank_test)
# NIFTY 50
z_nifty_test <- (
  test_data$NIFTY50_Aligned_Log_Return -
    mu_nifty_test
) / sigma_nifty_test

# NIFTY Bank
z_bank_test <- (
  test_data$NIFTYBANK_Aligned_Log_Return -
    mu_bank_test
) / sigma_bank_test

# Combine
test_residuals <- data.frame(
  Date = test_data$Date,
  NIFTY50 = as.numeric(z_nifty_test),
  NIFTYBANK = as.numeric(z_bank_test)
)

library(rugarch)

# Extract training distribution parameters
nu_nifty_train <- coef(fit_nifty_train)["shape"]
xi_nifty_train <- coef(fit_nifty_train)["skew"]

nu_bank_train <- coef(fit_bank_train)["shape"]

# NIFTY 50 PIT
u_train <- pdist(
  "sstd",
  q = train_residuals$NIFTY50,
  mu = 0,
  sigma = 1,
  shape = nu_nifty_train,
  skew = xi_nifty_train
)

# NIFTY Bank PIT
v_train <- pdist(
  "std",
  q = train_residuals$NIFTYBANK,
  mu = 0,
  sigma = 1,
  shape = nu_bank_train
)

copula_train <- cbind(
  U = as.numeric(u_train),
  V = as.numeric(v_train)
)

# NIFTY 50 testing PIT
u_test <- pdist(
  "sstd",
  q = test_residuals$NIFTY50,
  mu = 0,
  sigma = 1,
  shape = nu_nifty_train,
  skew = xi_nifty_train
)

# NIFTY Bank testing PIT
v_test <- pdist(
  "std",
  q = test_residuals$NIFTYBANK,
  mu = 0,
  sigma = 1,
  shape = nu_bank_train
)

copula_test <- cbind(
  U = as.numeric(u_test),
  V = as.numeric(v_test)
)

library(copula)

# Gaussian
fit_gaussian_train <- fitCopula(
  normalCopula(dim = 2),
  data = copula_train,
  method = "ml"
)

# Student-t
fit_t_train <- fitCopula(
  tCopula(
    dim = 2,
    df = 5,
    df.fixed = FALSE
  ),
  data = copula_train,
  method = "ml"
)

# Clayton
fit_clayton_train <- fitCopula(
  claytonCopula(dim = 2),
  data = copula_train,
  method = "ml"
)

# Gumbel
fit_gumbel_train <- fitCopula(
  gumbelCopula(dim = 2),
  data = copula_train,
  method = "ml"
)
# Extract fitted copulas
cop_gaussian <- fit_gaussian_train@copula
cop_t <- fit_t_train@copula
cop_clayton <- fit_clayton_train@copula
cop_gumbel <- fit_gumbel_train@copula

thresholds <- c(0.01, 0.025, 0.05)

# Empirical testing probabilities
empirical_prob <- sapply(
  thresholds,
  function(q) {
    mean(
      copula_test[,1] <= q &
        copula_test[,2] <= q
    )
  }
)

# Fitted copula probabilities
model_prob <- function(cop, thresholds) {
  sapply(
    thresholds,
    function(q) {
      as.numeric(pCopula(c(q, q), cop))
    }
  )
}

prob_gaussian <- model_prob(cop_gaussian, thresholds)

prob_clayton <- model_prob(cop_clayton, thresholds)
prob_gumbel <- model_prob(cop_gumbel, thresholds)

probability_comparison <- data.frame(
  Threshold = thresholds,
  Empirical = empirical_prob,
  Gaussian = prob_gaussian,
 
  Clayton = prob_clayton,
  Gumbel = prob_gumbel
)

print(probability_comparison)
model_matrix <- cbind(
  Gaussian = prob_gaussian,
  
  Clayton = prob_clayton,
  Gumbel = prob_gumbel
)

mae <- apply(
  model_matrix,
  2,
  function(x) mean(abs(x - empirical_prob))
)

mse <- apply(
  model_matrix,
  2,
  function(x) mean((x - empirical_prob)^2)
)

error_comparison <- data.frame(
  Copula = names(mae),
  MAE = as.numeric(mae),
  MSE = as.numeric(mse)
)

error_comparison <- error_comparison[
  order(error_comparison$MSE),
]

print(error_comparison)
hist(
  copula_train[,1],
  main = "NIFTY 50 Training PIT",
  xlab = "U"
)

hist(
  copula_train[,2],
  main = "NIFTY Bank Training PIT",
  xlab = "V"
)

summary(fit_gaussian_train)

summary(fit_t_train)

summary(fit_clayton_train)

summary(fit_gumbel_train)
ll_t <- sum(
  log(dCopula(copula_test, cop_t))
)

ll_clayton <- sum(
  log(dCopula(copula_test, cop_clayton))
)

ll_gumbel <- sum(
  log(dCopula(copula_test, cop_gumbel))
)
ll_gaussian <- sum(
  log(dCopula(copula_test, cop_gaussian))
)
oos_results <- data.frame(
  Copula = c(
    "Gaussian",
    "Student-t",
    "Clayton",
    "Gumbel"
  ),
  
  Test_LogLikelihood = c(
    ll_gaussian,
    ll_t,
    ll_clayton,
    ll_gumbel
  )
)

oos_results$Average_Negative_LogLikelihood <-
  -oos_results$Test_LogLikelihood / nrow(copula_test)

oos_results <- oos_results[
  order(oos_results$Average_Negative_LogLikelihood),
]

print(oos_results)
prob_gaussian <- model_prob(cop_gaussian, thresholds)



prob_clayton <- model_prob(cop_clayton, thresholds)

prob_gumbel <- model_prob(cop_gumbel, thresholds)
prob_t <- c(
  0.005223190559908864,
  0.013687754412277398,
  0.028729772486755917
)
model_matrix <- cbind(
  Gaussian = prob_gaussian,
  Student_t = prob_t,
  Clayton = prob_clayton,
  Gumbel = prob_gumbel
)
mae <- apply(model_matrix, 2, function(x) {
  mean(abs(x - empirical_prob))
})

mse <- apply(model_matrix, 2, function(x) {
  mean((x - empirical_prob)^2)
})

error_comparison <- data.frame(
  Copula = names(mae),
  MAE = as.numeric(mae),
  MSE = as.numeric(mse)
)

error_comparison <- error_comparison[
  order(error_comparison$MAE), ]

print(error_comparison)
sigma_nifty_train <- as.numeric(
  sigma(fit_nifty_train)[1:train_size]
)

sigma_bank_train <- as.numeric(
  sigma(fit_bank_train)[1:train_size]
)


length(sigma_nifty_train)
length(sigma_bank_train)

head(sigma_nifty_train)
head(sigma_bank_train)


length(sigma_nifty_train)
length(sigma_bank_train)

length(z_nifty_train)
length(z_bank_train)

nrow(train_residuals)
nrow(copula_train)


rank_nifty <- rank(sigma_nifty_train) / length(sigma_nifty_train)

rank_bank <- rank(sigma_bank_train) / length(sigma_bank_train)

combined_volatility <- (rank_nifty + rank_bank) / 2
threshold_nifty <- quantile(sigma_nifty_train, 0.75)

threshold_bank <- quantile(sigma_bank_train, 0.75)
high_volatility <- (
  rank_nifty > 0.75 &
    rank_bank > 0.75
)

table(high_volatility)

copula_normal <- copula_train[!high_volatility, ]

copula_high <- copula_train[high_volatility, ]

nrow(copula_normal)

nrow(copula_high)
head(copula_normal)

head(copula_high)


fit_gaussian_normal <- fitCopula(
  normalCopula(dim = 2),
  data = copula_normal,
  method = "ml"
)

fit_gaussian_high <- fitCopula(
  normalCopula(dim = 2),
  data = copula_high,
  method = "ml"
)

summary(fit_gaussian_normal)

summary(fit_gaussian_high)

fit_clayton_normal <- fitCopula(
  claytonCopula(dim = 2),
  data = copula_normal,
  method = "ml"
)
fit_clayton_high <- fitCopula(
  claytonCopula(dim = 2),
  data = copula_high,
  method = "ml"
)
summary(fit_clayton_normal)

summary(fit_clayton_high)
lambda_normal <- 2^(-1 / 2.949)

lambda_high <- 2^(-1 / 4.489)

print(lambda_normal)
print(lambda_high)

fit_gumbel_normal <- fitCopula(
  gumbelCopula(dim = 2),
  data = copula_normal,
  method = "ml"
)
fit_gumbel_high <- fitCopula(
  gumbelCopula(dim = 2),
  data = copula_high,
  method = "ml"
)

summary(fit_gumbel_normal)

summary(fit_gumbel_high)
lambda_U_normal <- 2 - 2^(1 / 2.278)

lambda_U_high <- 2 - 2^(1 / 2.906)

print(lambda_U_normal)
print(lambda_U_high)

fit_t_normal <- fitCopula(
  tCopula(dim = 2, df = 5, df.fixed = FALSE),
  data = copula_normal,
  method = "ml"
)
fit_t_high <- fitCopula(
  tCopula(dim = 2, df = 5, df.fixed = FALSE),
  data = copula_high,
  method = "ml"
)
summary(fit_t_normal)

summary(fit_t_high)
regime_results <- data.frame(

  Copula = c(
    "Gaussian", "Gaussian",
    "Clayton", "Clayton",
    "Gumbel", "Gumbel",
    "Student-t", "Student-t"
  ),

  Regime = rep(
    c("Normal", "High"),
    4
  ),

  Parameter1 = c(
    0.7939, 0.8780,
    2.949, 4.489,
    2.278, 2.906,
    0.8026, 0.8788
  ),

  Parameter2 = c(
    NA, NA,
    NA, NA,
    NA, NA,
    5.0976, 7.0460
  )
)

print(regime_results)

# Gaussian parameters
rho_g_normal <- coef(fit_gaussian_normal)[1]
rho_g_high <- coef(fit_gaussian_high)[1]

# Clayton parameters
theta_c_normal <- coef(fit_clayton_normal)[1]
theta_c_high <- coef(fit_clayton_high)[1]

# Gumbel parameters
alpha_gu_normal <- coef(fit_gumbel_normal)[1]
alpha_gu_high <- coef(fit_gumbel_high)[1]

# Student-t parameters
rho_t_normal <- coef(fit_t_normal)[1]
df_t_normal <- coef(fit_t_normal)[2]

rho_t_high <- coef(fit_t_high)[1]
df_t_high <- coef(fit_t_high)[2]

# Gaussian
gaussian_L <- c(0, 0)
gaussian_U <- c(0, 0)

# Clayton
clayton_L <- c(
  2^(-1/theta_c_normal),
  2^(-1/theta_c_high)
)

clayton_U <- c(0, 0)

# Gumbel
gumbel_L <- c(0, 0)

gumbel_U <- c(
  2 - 2^(1/alpha_gu_normal),
  2 - 2^(1/alpha_gu_high)
)

# Student-t
t_tail <- function(rho, df) {
  2 * pt(
    -sqrt((df + 1) * (1-rho)/(1+rho)),
    df = df + 1
  )
}

student_L <- c(
  t_tail(rho_t_normal, df_t_normal),
  t_tail(rho_t_high, df_t_high)
)

student_U <- student_L
tail_comparison <- data.frame(
  Copula = rep(
    c("Gaussian", "Student-t", "Clayton", "Gumbel"),
    each = 2
  ),
  
  Regime = rep(
    c("Normal", "High"),
    4
  ),
  
  Lower_Tail = c(
    gaussian_L,
    student_L,
    clayton_L,
    gumbel_L
  ),
  
  Upper_Tail = c(
    gaussian_U,
    student_U,
    clayton_U,
    gumbel_U
  )
)

print(tail_comparison)

thresholds <- c(0.01, 0.025, 0.05)

empirical_normal <- sapply(thresholds, function(q) {
  mean(copula_normal[,1] <= q &
         copula_normal[,2] <= q)
})

empirical_high <- sapply(thresholds, function(q) {
  mean(copula_high[,1] <= q &
         copula_high[,2] <= q)
})

probability_regimes <- data.frame(
  Threshold = thresholds,
  Normal = empirical_normal,
  High = empirical_high
)

print(probability_regimes)

for (q in thresholds) {
  
  normal_event <- (
    copula_normal[,1] <= q &
      copula_normal[,2] <= q
  )
  
  high_event <- (
    copula_high[,1] <= q &
      copula_high[,2] <= q
  )
  
  normal_count <- sum(normal_event)
  high_count <- sum(high_event)
  
  test_result <- prop.test(
    x = c(normal_count, high_count),
    n = c(length(normal_event), length(high_event)),
    alternative = "two.sided",
    correct = FALSE
  )
  
  cat("\nThreshold:", q, "\n")
  cat("Normal events:", normal_count, "\n")
  cat("High-volatility events:", high_count, "\n")
  print(test_result)
}
cop_gaussian_normal <- fit_gaussian_normal@copula
cop_gaussian_high <- fit_gaussian_high@copula

cop_clayton_normal <- fit_clayton_normal@copula
cop_clayton_high <- fit_clayton_high@copula

cop_gumbel_normal <- fit_gumbel_normal@copula
cop_gumbel_high <- fit_gumbel_high@copula
thresholds <- c(0.01, 0.025, 0.05)

model_prob <- function(cop, thresholds) {
  sapply(thresholds, function(q) {
    as.numeric(pCopula(c(q, q), cop))
  })
}

prob_gaussian_normal <- model_prob(
  cop_gaussian_normal, thresholds
)

prob_gaussian_high <- model_prob(
  cop_gaussian_high, thresholds
)

prob_clayton_normal <- model_prob(
  cop_clayton_normal, thresholds
)

prob_clayton_high <- model_prob(
  cop_clayton_high, thresholds
)

prob_gumbel_normal <- model_prob(
  cop_gumbel_normal, thresholds
)

prob_gumbel_high <- model_prob(
  cop_gumbel_high, thresholds
)

model_regime_comparison <- data.frame(
  Threshold = thresholds,
  
  Gaussian_Normal = prob_gaussian_normal,
  Gaussian_High = prob_gaussian_high,
  
  Clayton_Normal = prob_clayton_normal,
  Clayton_High = prob_clayton_high,
  
  Gumbel_Normal = prob_gumbel_normal,
  Gumbel_High = prob_gumbel_high
)

print(model_regime_comparison)
percentage_increase <- data.frame(
  Threshold = thresholds,
  
  Gaussian = (
    (prob_gaussian_high / prob_gaussian_normal) - 1
  ) * 100,
  
  Clayton = (
    (prob_clayton_high / prob_clayton_normal) - 1
  ) * 100,
  
  Gumbel = (
    (prob_gumbel_high / prob_gumbel_normal) - 1
  ) * 100
)

print(percentage_increase)

ll_pooled <- as.numeric(logLik(fit_gaussian_train))
ll_normal <- as.numeric(logLik(fit_gaussian_normal))
ll_high <- as.numeric(logLik(fit_gaussian_high))

ll_pooled
ll_normal
ll_high
# Likelihood-ratio statistic
LR_gaussian <- 2 * (
  ll_normal + ll_high - ll_pooled
)

# Degrees of freedom = 2 parameters - 1 parameter
df_gaussian <- 1

# P-value
p_gaussian <- pchisq(
  LR_gaussian,
  df = df_gaussian,
  lower.tail = FALSE
)

LR_gaussian
p_gaussian
# Restricted pooled Clayton copula
fit_clayton_pooled <- fitCopula(
  claytonCopula(dim = 2),
  data = copula_train,
  method = "ml"
)

ll_clayton_pooled <- as.numeric(logLik(fit_clayton_pooled))
ll_clayton_normal <- as.numeric(logLik(fit_clayton_normal))
ll_clayton_high <- as.numeric(logLik(fit_clayton_high))

LR_clayton <- 2 * (
  ll_clayton_normal + ll_clayton_high - ll_clayton_pooled
)

p_clayton <- pchisq(
  LR_clayton, df = 1, lower.tail = FALSE
)

c(LR = LR_clayton, df = 1, p_value = p_clayton)
# Restricted pooled Gumbel copula
fit_gumbel_pooled <- fitCopula(
  gumbelCopula(dim = 2),
  data = copula_train,
  method = "ml"
)

ll_gumbel_pooled <- as.numeric(logLik(fit_gumbel_pooled))
ll_gumbel_normal <- as.numeric(logLik(fit_gumbel_normal))
ll_gumbel_high <- as.numeric(logLik(fit_gumbel_high))

LR_gumbel <- 2 * (
  ll_gumbel_normal + ll_gumbel_high - ll_gumbel_pooled
)

p_gumbel <- pchisq(
  LR_gumbel, df = 1, lower.tail = FALSE
)

c(LR = LR_gumbel, df = 1, p_value = p_gumbel)




# NIFTY 50 marginal parameters
coef(fit_nifty_train)

# NIFTY Bank marginal parameters
coef(fit_bank_train)

# Distribution specifications
fit_nifty_train@model$modeldesc$distribution
fit_bank_train@model$modeldesc$distribution

# 1. Extract conditional means and volatilities

mu_nifty_train <- as.numeric(fitted(fit_nifty_train))
sigma_nifty_train <- as.numeric(sigma(fit_nifty_train))

mu_bank_train <- as.numeric(fitted(fit_bank_train))
sigma_bank_train <- as.numeric(sigma(fit_bank_train))


# 2. Check lengths

length(mu_nifty_train)
length(sigma_nifty_train)

length(mu_bank_train)
length(sigma_bank_train)

# Tail probabilities
thresholds <- c(0.01, 0.025, 0.05)

# Extract marginal distribution parameters
par_nifty <- coef(fit_nifty_train)
par_bank <- coef(fit_bank_train)

# NIFTY 50 VaR
VaR_nifty <- sapply(thresholds, function(q) {
  
  mu_nifty_train +
    sigma_nifty_train *
    qdist(
      "sstd",
      p = q,
      mu = 0,
      sigma = 1,
      shape = par_nifty["shape"],
      skew = par_nifty["skew"]
    )
})

# NIFTY Bank VaR
VaR_bank <- sapply(thresholds, function(q) {
  
  mu_bank_train +
    sigma_bank_train *
    qdist(
      "std",
      p = q,
      mu = 0,
      sigma = 1,
      shape = par_bank["shape"]
    )
})
# Regime indicator
normal_index <- !high_volatility
high_index <- high_volatility

# Average conditional VaR across observations
VaR_summary <- data.frame(
  Threshold = thresholds,
  
  NIFTY50_Normal = colMeans(
    VaR_nifty[normal_index, , drop = FALSE]
  ),
  
  NIFTY50_High = colMeans(
    VaR_nifty[high_index, , drop = FALSE]
  ),
  
  Bank_Normal = colMeans(
    VaR_bank[normal_index, , drop = FALSE]
  ),
  
  Bank_High = colMeans(
    VaR_bank[high_index, , drop = FALSE]
  )
)

print(VaR_summary)

dim(VaR_nifty)
dim(VaR_bank)

head(VaR_nifty)
head(VaR_bank)

# 1. Extract fitted copula objects

copulas_normal <- list(
  Gaussian = fit_gaussian_normal@copula,
  Clayton  = fit_clayton_normal@copula,
  Gumbel   = fit_gumbel_normal@copula
)

copulas_high <- list(
  Gaussian = fit_gaussian_high@copula,
  Clayton  = fit_clayton_high@copula,
  Gumbel   = fit_gumbel_high@copula
)


# 2. Function to calculate conditional PIT threshold

calculate_covar_pit <- function(copula, q) {
  
  solution <- uniroot(
    function(v) {
      pCopula(c(q, v), copula) - q * q
    },
    lower = 1e-8,
    upper = 1 - 1e-8
  )
  
  return(solution$root)
}


# 3. Calculate thresholds for all copulas and regimes

thresholds <- c(0.01, 0.025, 0.05)

pit_results <- list()

for (regime in c("Normal", "High")) {
  
  current_copulas <- if (regime == "Normal") {
    copulas_normal
  } else {
    copulas_high
  }
  
  for (copula_name in names(current_copulas)) {
    
    pit_results[[paste(regime, copula_name, sep = "_")]] <-
      sapply(thresholds, function(q) {
        calculate_covar_pit(
          current_copulas[[copula_name]], q
        )
      })
  }
}

# 4. Display results

pit_results
# 1. Create an empty list to store CoVaR results
covar_results <- list()

# 2. Loop through both volatility regimes
for (regime in c("Normal", "High")) {
  
  # Identify observations belonging to the regime
  regime_index <- if (regime == "Normal") {
    !high_volatility
  } else {
    high_volatility
  }
  
  # 3. Loop through the three copulas
  for (copula_name in c("Gaussian", "Clayton", "Gumbel")) {
    
    # Retrieve the three PIT thresholds
    v_values <- pit_results[[paste(regime, copula_name, sep = "_")]]
    
    # 4. Calculate CoVaR at each threshold
    for (j in seq_along(thresholds)) {
      
      v <- v_values[j]
      
      # Standardized Student-t quantile
      z_quantile <- qdist(
        "std",
        p = v,
        mu = 0,
        sigma = 1,
        shape = par_bank["shape"]
      )
      
      # Convert into positive-loss CoVaR
      covar_daily <- -(
        mu_bank_train[regime_index] +
          sigma_bank_train[regime_index] * z_quantile
      )
      
      # Store the average CoVaR
      covar_results[[paste(regime, copula_name, thresholds[j], sep = "_")]] <-
        mean(covar_daily)
    }
  }
}

# 5. Display results
covar_results

# Check sample sizes
nrow(copula_train)
length(high_volatility)

length(train_data$NIFTY50_Aligned_Log_Return)
length(train_data$NIFTYBANK_Aligned_Log_Return)

length(z_nifty_train)
length(z_bank_train)
# 1. Function to calculate standardized innovation ES
calculate_innovation_ES <- function(distribution, q, shape, skew = NULL) {
  
  quantile_function <- function(p) {
    
    if (distribution == "sstd") {
      
      qdist(
        "sstd",
        p = p,
        mu = 0,
        sigma = 1,
        shape = shape,
        skew = skew
      )
      
    } else {
      
      qdist(
        "std",
        p = p,
        mu = 0,
        sigma = 1,
        shape = shape
      )
    }
  }
  
  # Integrate the lower-tail quantile function
  integral <- integrate(
    quantile_function,
    lower = 1e-8,
    upper = q,
    subdivisions = 1000
  )$value
  
  # Conditional average standardized innovation
  integral / q
}


# 2. Calculate ES for each threshold
ES_innovation_nifty <- sapply(thresholds, function(q) {
  
  calculate_innovation_ES(
    "sstd",
    q,
    par_nifty["shape"],
    par_nifty["skew"]
  )
})

ES_innovation_bank <- sapply(thresholds, function(q) {
  
  calculate_innovation_ES(
    "std",
    q,
    par_bank["shape"]
  )
})


# 3. Convert into daily positive-loss ES
ES_nifty <- -sweep(
  sigma_nifty_train %o% ES_innovation_nifty,
  1,
  mu_nifty_train,
  "+"
)

ES_bank <- -sweep(
  sigma_bank_train %o% ES_innovation_bank,
  1,
  mu_bank_train,
  "+"
)


# 4. Display dimensions
dim(ES_nifty)
dim(ES_bank)

# NIFTY 50 Expected Shortfall
ES_summary <- data.frame(
  
  Threshold = thresholds,
  
  NIFTY50_Normal = colMeans(
    ES_nifty[!high_volatility, , drop = FALSE]
  ),
  
  NIFTY50_High = colMeans(
    ES_nifty[high_volatility, , drop = FALSE]
  ),
  
  Bank_Normal = colMeans(
    ES_bank[!high_volatility, , drop = FALSE]
  ),
  
  Bank_High = colMeans(
    ES_bank[high_volatility, , drop = FALSE]
  )
)

print(ES_summary)



# ==========================================
# CONDITIONAL EXPECTED SHORTFALL (CoES)
# Gaussian, Clayton and Gumbel copulas
# Normal and High volatility regimes
# ==========================================

# 1. Extract marginal distribution parameter

shape_bank <- as.numeric(par_bank["shape"])


# 2. Define numerical derivative of copula CDF
# Derivative with respect to the second PIT variable

copula_derivative_v <- function(copula, q, s) {
  
  vapply(s, function(si) {
    
    h <- min(1e-5, si / 2, (1 - si) / 2)
    
    upper_value <- as.numeric(
      pCopula(c(q, si + h), copula)
    )
    
    lower_value <- as.numeric(
      pCopula(c(q, si - h), copula)
    )
    
    (upper_value - lower_value) / (2 * h)
    
  }, numeric(1))
}


# 3. Calculate conditional expected standardized innovation

calculate_conditional_ES_z <- function(copula, q, v) {
  
  joint_probability <- as.numeric(
    pCopula(c(q, v), copula)
  )
  
  numerator <- integrate(
    
    function(s) {
      
      z_quantile <- as.numeric(
        qdist(
          "std",
          p = s,
          mu = 0,
          sigma = 1,
          shape = shape_bank
        )
      )
      
      derivative <- copula_derivative_v(
        copula, q, s
      )
      
      z_quantile * derivative
    },
    
    lower = 1e-9,
    upper = v,
    subdivisions = 1000,
    rel.tol = 1e-5
  )$value
  
  numerator / joint_probability
}


# 4. Prepare fitted copulas

copulas_normal <- list(
  Gaussian = fit_gaussian_normal@copula,
  Clayton = fit_clayton_normal@copula,
  Gumbel = fit_gumbel_normal@copula
)

copulas_high <- list(
  Gaussian = fit_gaussian_high@copula,
  Clayton = fit_clayton_high@copula,
  Gumbel = fit_gumbel_high@copula
)


# 5. Calculate CoES for all regimes and copulas

CoES_results <- list()

for (regime in c("Normal", "High")) {
  
  regime_index <- if (regime == "Normal") {
    !high_volatility
  } else {
    high_volatility
  }
  
  current_copulas <- if (regime == "Normal") {
    copulas_normal
  } else {
    copulas_high
  }
  
  for (copula_name in names(current_copulas)) {
    
    current_copula <- current_copulas[[copula_name]]
    
    for (j in seq_along(thresholds)) {
      
      q <- thresholds[j]
      
      v <- pit_results[[
        paste(regime, copula_name, sep = "_")
      ]][j]
      
      # Conditional standardized innovation ES
      
      z_ES <- calculate_conditional_ES_z(
        current_copula, q, v
      )
      
      # Daily positive-loss conditional ES
      
      daily_CoES <- -(
        mu_bank_train[regime_index] +
          sigma_bank_train[regime_index] * z_ES
      )
      
      # Store average CoES
      
      CoES_results[[
        paste(regime, copula_name, q, sep = "_")
      ]] <- mean(daily_CoES)
    }
  }
}


# 6. Display results

length(CoES_results)

CoES_results


# Check that all CoES estimates are finite
length(CoES_results)

all(is.finite(unlist(CoES_results)))

# Export results for our final analysis
saveRDS(
  list(
    CoVaR = covar_results,
    CoES = CoES_results,
    ES = ES_summary,
    PIT = pit_results
  ),
  "Copula_Risk_Results.rds"
)


# ==========================================
# CORRECTED STUDENT-t CoVaR AND CoES
# ==========================================

# 1. NIFTY Bank marginal degrees of freedom
shape_bank <- as.numeric(par_bank["shape"])


# 2. Student-t copula parameters
student_t_parameters <- list(
  Normal = list(rho = 0.8026, df = 5.0976),
  High   = list(rho = 0.8788, df = 7.0460)
)


# 3. Conditional CDF from the Student-t copula
conditional_t_cdf <- function(q, s, rho, df) {
  
  x <- qt(q, df)
  y <- qt(s, df)
  
  scale <- sqrt(
    (df + y^2) * (1 - rho^2) / (df + 1)
  )
  
  pt(
    (x - rho * y) / scale,
    df = df + 1
  )
}


# 4. Find conditional PIT threshold
calculate_t_pit <- function(q, rho, df) {
  
  joint_probability <- function(v) {
    
    integrate(
      function(s) {
        conditional_t_cdf(q, s, rho, df)
      },
      lower = 1e-10,
      upper = v,
      subdivisions = 1000,
      rel.tol = 1e-7
    )$value
  }
  
  uniroot(
    function(v) joint_probability(v) - q^2,
    lower = 1e-10,
    upper = q
  )$root
}


# 5. Calculate CoVaR and CoES
student_t_results <- list()

for (regime in c("Normal", "High")) {
  
  rho <- student_t_parameters[[regime]]$rho
  df <- student_t_parameters[[regime]]$df
  
  regime_index <- if (regime == "Normal") {
    !high_volatility
  } else {
    high_volatility
  }
  
  for (q in thresholds) {
    
    # Conditional PIT threshold
    v <- calculate_t_pit(q, rho, df)
    
    # NIFTY Bank marginal quantile
    z_covar <- qdist(
      "std",
      p = v,
      mu = 0,
      sigma = 1,
      shape = shape_bank
    )
    
    # Integrate NIFTY Bank marginal quantiles
    # weighted by Student-t copula conditional CDF
    numerator <- integrate(
      function(s) {
        
        z_bank <- qdist(
          "std",
          p = s,
          mu = 0,
          sigma = 1,
          shape = shape_bank
        )
        
        z_bank * conditional_t_cdf(
          q, s, rho, df
        )
      },
      lower = 1e-10,
      upper = v,
      subdivisions = 1000,
      rel.tol = 1e-7
    )$value
    
    # Conditional standardized innovation ES
    z_ES <- numerator / q^2
    
    # Daily positive-loss CoVaR
    daily_covar <- -(
      mu_bank_train[regime_index] +
        sigma_bank_train[regime_index] * z_covar
    )
    
    # Daily positive-loss CoES
    daily_coes <- -(
      mu_bank_train[regime_index] +
        sigma_bank_train[regime_index] * z_ES
    )
    
    student_t_results[[
      paste(regime, q, sep = "_")
    ]] <- c(
      PIT = v,
      CoVaR = mean(daily_covar),
      CoES = mean(daily_coes)
    )
  }
}








# 6. Display corrected results
student_t_results



