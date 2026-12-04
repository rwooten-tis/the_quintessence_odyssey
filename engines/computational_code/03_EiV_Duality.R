# -------------------------------------------------------------------------
# Errors-in-Variables (EiV) Simulation
# 03_EiV_Duality.R
# Demonstrating Attenuation Bias in Ordinary Least Squares (OLS)
# -------------------------------------------------------------------------

set.seed(42)  # Ensure reproducibility
windowsFonts("A" = windowsFont("Times New Roman"))

# 1. Simulation Parameters
n <- 1000          # Number of observations
beta_0 <- 2        # True intercept
beta_1 <- 3.5      # True slope (latent relationship)
sigma_e <- 1.5     # Standard deviation of the structural equation error (\epsilon)
sigma_u <- 2.0     # Standard deviation of the measurement error in X (u)

# 2. Generate True (Latent) Data
#x_true <- rnorm(n, mean = 10, sd = 3) # Latent independent variable
x_true <- runif(n, 1, 29) # Latent independent variable
y_true <- beta_0 + beta_1 * x_true     # True underlying deterministic response

# 3. Inject Errors
e <- rnorm(n, mean = 0, sd = sigma_e)  # Structural equation error
y_obs <- y_true + e                   # Observed dependent variable

u <- rnorm(n, mean = 0, sd = sigma_u)  # Measurement error in independent variable
x_obs <- x_true + u                   # Observed independent variable (W)

# 4. Model Estimation
# Model I: Ideal OLS using the unobserved true latent variable
model_ideal <- lm(y_obs ~ x_true)
summary(model_ideal)

# Model II: Naive OLS using the observed contaminated variable (EiV baseline)
model_naive <- lm(y_obs ~ x_obs)
summary(model_naive)
gamma <- coef(model_naive)

y_naive_est <- predict(model_naive)

# 6. Theoretical vs. Empirical Attenuation Verification
# Reliability ratio \lambda = var(X_true) / (var(X_true) + var(u))
var_x_true <- var(x_true)
lambda_theoretical <- var_x_true / (var_x_true + sigma_u^2)
beta_1_attenuated <- beta_1 * lambda_theoretical

y_attenuated_est <- gamma[1] + beta_1_attenuated * x_obs

# 7. Linear Unity Model 
n <- length(x_obs)
x_obs_shifted <- x_obs + min(0,min(x_obs))
unity <- rep(1,n)
model_uma_linear <- lm(unity ~ -1 + x_obs_shifted + y_obs)
summary(model_uma_linear)
alpha_linear <- coef(model_uma_linear)
beta_uma_linear_shifted <- c(1,-alpha_linear[1])/alpha_linear[2]
beta_uma_linear <- beta_uma_linear_shifted + beta_uma_linear_shifted[2]*c(min(x_obs),0)
y_uma_linear_est <- (1 - alpha_linear[1] * x_obs_shifted)/alpha_linear[2]

# 8. Higher dimensional embedding

model_uma <- lm(unity ~ -1 + x_obs_shifted + y_obs + x_obs_shifted*y_obs + I(x_obs_shifted^2) + I(y_obs^2))
summary(model_uma)
alpha <- coef(model_uma)
A_y <- rep(alpha[4],n)
B_y <- rep(alpha[2],n) + alpha[5] * x_obs_shifted
C_y <- alpha[1] * x_obs_shifted + alpha[3] * x_obs_shifted^2 - unity
D_y <- B_y^2 - 4*A_y*C_y
length(D_y[D_y<0])
est_lower <- (-B_y - sqrt(D_y))/(2*A_y)
est_upper <- (-B_y + sqrt(D_y))/(2*A_y)

y_uma_est <- ifelse(abs(est_lower - y_obs) < abs(est_upper - y_obs), est_lower, est_upper)

# 8. Higher dimensional embedding

model_uma_interactive <- lm(unity ~ -1 + x_obs_shifted + y_obs + x_obs_shifted*y_obs)
summary(model_uma_interactive)
alpha <- coef(model_uma_interactive)

y_uma_interactive_est <- (unity - alpha[1] * x_obs_shifted)/(alpha[2] + alpha[3] * x_obs_shifted)


mse_uma_y <- mean((y_uma_est - y_true)^2)
mse_naive_y <- mean((predict(model_naive) - y_true)^2)
mse_attenuated_y <- mean((y_attenuated_est - y_true)^2)
est_mse_uma_y <- mean((y_uma_est - y_obs)^2)
est_mse_naive_y <- mean((predict(model_naive) - y_obs)^2)
est_mse_a <- mean((y_attenuated_est - y_obs)^2)



# 9. Visualization
windowsFonts("A" = windowsFont("Times New Roman")) # Set traditional clean typography

plot(x_obs, y_true, col = 1, pch = 16, cex = 1, 
     family = "A", main = "Errors-in-Variables: Attenuation Bias",
     xlab = "Independent Variable (X)", ylab = "Dependent Variable (Y)")
points(x_obs, y_obs, col = 3, pch = 16)
points(x_obs, predict(model_naive), col = 4, pch = 16)
points(x_obs, y_attenuated_est, col = 5, pch = 16)
points(x_obs, y_uma_linear_est, col = 6, pch = 16)
points(x_obs, y_uma_est, col = 7, pch = 16)

colors <- c(1,3:7)

legend("topleft",
       legend = c("True Value of y", "Observed Value of y", "Naive est y", "Attenuated est y", "UMA linear est y", "UMA est y"),
       col = colors, pch = 16)

plot(x_true, y_true, col = 1, pch = 16, cex = 1, 
     family = "A", main = "Errors-in-Variables: Attenuation Bias",
     xlab = "Independent Variable (X)", ylab = "Dependent Variable (Y)")
points(x_true, y_obs, col = 3, pch = 16)
points(x_true, predict(model_naive), col = 4, pch = 16)
points(x_true, y_attenuated_est, col = 5, pch = 16)
points(x_true, y_uma_linear_est, col = 6, pch = 16)
points(x_true, y_uma_est, col = 7, pch = 16)

colors <- c(1,3:7)

legend("topleft",
       legend = c("True Value of y", "Observed Value of y", "Naive est y", "Attenuated est y", "UMA linear est y", "UMA est y"),
       col = colors, pch = 16)
       
# 5. Summarize Results
print_report <- function(){
cat("Correlation Naive Model and Observed y              ",cor(y_obs,predict(model_naive)),"\n")
cat("Correlation Attenuated Model and Observed y         ",cor(y_obs,y_attenuated_est),"\n")
cat("Correlation Linear Unity Model and Observed y       ",cor(y_obs,y_uma_linear_est),"\n")
cat("Correlation Interactive Unity Model and Observed y  ",cor(y_obs,y_uma_interactive_est),"\n")
cat("Correlation Second Order Unity Model and Observed y ",cor(y_obs,y_uma_est),"\n\n")

cat("Correlation Naive Model and True y              ",cor(y_true,predict(model_naive)),"\n")
cat("Correlation Attenuated Model and True y         ",cor(y_true,y_attenuated_est),"\n")
cat("Correlation Linear Unity Model and True y       ",cor(y_true,y_uma_linear_est),"\n")
cat("Correlation Interactive Unity Model and True y  ",cor(y_true,y_uma_interactive_est),"\n")
cat("Correlation Second Order Unity Model and True y ",cor(y_true,y_uma_est),"\n")
}

print_report()