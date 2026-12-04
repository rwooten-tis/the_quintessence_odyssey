# =====================================================================
# TEMPORAL IMPLICIT STRUCTURES (TIS)
# 10_Nonlinear_Inverse_Scaling_and_Hyperbolic_Boundary.R
# =====================================================================

# 1. Initialization and Parameter Setup
set.seed(321)
n <- 30
p <- seq(0, 1, length.out = n)

# Generate synthetic inverse/hyperbolic data with multi-directional noise
x <- 200 / (2 + 50 * p) + rnorm(n, 0, 2)
y <- 20 * (2 + 50 * p) + rnorm(n, 0, 2)

# Optional initial distribution checks
# boxplot(x)
# boxplot(y)

# 2. Standard Regression Analysis (SRA) Benchmarks
model_sra_1 <- lm(y ~ x)
summary(model_sra_1)

model_sra_2 <- lm(y ~ I(1 / x))
summary(model_sra_2)

# 3. Spatiotemporal Unity Model Analysis (UMA)
unity <- rep(1, n)

# UMA Model Variant 1: Full Interactive Terms
model_uma_1 <- lm(unity ~ -1 + x + y + I(x * y))
summary(model_uma_1)
alpha_1 <- coef(model_uma_1)
y_uma_est_1 <- (unity - alpha_1[1] * x) / (alpha_1[2] + alpha_1[3] * x)

# UMA Model Variant 2: Pure Product Constraint
model_uma_2 <- lm(unity ~ -1 + I(x * y))
summary(model_uma_2)
alpha_2 <- coef(model_uma_2)
y_uma_est_2 <- unity / (alpha_2[1] * x)

# 4. Comparative Evaluation Metrics
print_report <- function(){
  cat("Correlation (SRA Linear vs. Observed Y):", cor(y, predict(model_sra_1)), "\n")
  cat("Correlation (SRA Inverse vs. Observed Y):", cor(y, predict(model_sra_2)), "\n")
  cat("Correlation (UMA Model 1 vs. Observed Y):", cor(y, y_uma_est_1), "\n")
  cat("Correlation (UMA Model 2 vs. Observed Y):", cor(y, y_uma_est_2), "\n")
}

print_report()

# 5. Visualization Setup (Optional Supplementary Export)
# plot(x, y, pch = 16, ylim = c(0, max(y)), col = 1, xlab = "X", ylab = "Y")
# points(x, predict(model_sra_2), pch = 16, col = 5)
# points(x, y_uma_est_1, pch = 16, col = 6)
# points(x, y_uma_est_2, pch = 16, col = 7)
# legend("topright", legend = c("Observed", "SRA Inverse", "UMA Model 1", "UMA Model 2"), 
#        pch = 16, col = c(1, 5, 6, 7))
