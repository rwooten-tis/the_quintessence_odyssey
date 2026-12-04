# =====================================================================
# TEMPORAL IMPLICIT STRUCTURES (TIS)
# 11_Geometric_Validation.R
# =====================================================================

# 1. Initialization of Parameters
set.seed(123)
n <- 200
r <- 5
f <- 2
mx <- 0.1
my <- 0.2

time <- seq(from = 0, to = 10, length.out = n)
theta <- seq(from = 0, to = 2 * pi, length.out = n)
unity <- rep(1, n)

# 2. Generate System Data with Multi-Directional Systemic Noise
x <- r * cos(f * theta) + mx * time + rnorm(n, 0, 0.5)
y <- r * sin(f * theta) + my * time + rnorm(n, 0, 0.5)

# 3. Spatiotemporal Non-Response Analysis (UMA) on Evaluation Grid
a <- min(x) - 2
b <- max(x) + 2
c <- min(y) - 2
d <- max(y) + 2

# Optimized grid resolution to prevent memory overflow
X_grid <- seq(from = a, to = b, length.out = 100)
Y_grid <- seq(from = c, to = d, length.out = 100)
M <- expand.grid(X = X_grid, Y = Y_grid)

model_uma <- lm(unity ~ -1 + x + y + time + I(x^2) + I(y^2))
summary(model_uma)
alpha_uma <- coef(model_uma)

est_grid <- alpha_uma[1] * M$X + 
  alpha_uma[2] * M$Y + 
  alpha_uma[3] * time[1] + 
  alpha_uma[4] * M$X^2 + 
  alpha_uma[5] * M$Y^2

A_uma <- rep(alpha_uma[5],n)
B_uma <- rep(alpha_uma[3],n)
C_uma <- alpha_uma[1] * x + alpha_uma[3] * time + alpha_uma[4] * x^2 - unity
D_uma <- B_uma^2 - 4 * A_uma * C_uma
D_uma[D_uma < 0] = 0

y_est_lower <- (-B_uma - sqrt(D_uma))/(2*A_uma)
y_est_upper <- (-B_uma + sqrt(D_uma))/(2*A_uma)
y_est <- ifelse(abs(y - y_est_lower) < abs(y - y_est_upper),y_est_lower,y_est_upper)


normalize <- function(M){return((M - min(M))/(max(M) - min(M)))}
Col <- (normalize(abs(est_grid-1)))

# 5. Visualization Setup (Optional Supplementary Export)
#plot(M$X, M$Y, pch = 16, col = rgb(0.5-0.5*Col,0,0.95+0.05*Col,ifelse(Col>0.15,0,0.1)),
#     xlim = c(a, b), ylim = c(c, d), xlab = "X", ylab = "Y",cex = 2)
#points(x, y, pch = 16, col = 1,cex = 2)
#points(x, y_est, pch = 16, col = 7)


# 6. Evaluation Metrics
cor_root <- cor(y, y_est)
cat("Correlation (Estimated Y Root vs. Observed Y):", cor_root, "\n")


# 7. Temporal Rotational Analysis & Analytical Quadratic Root Tracking
model_tis <- lm(time ~ -1 + x + y + I(x^2) + I(y^2))
summary(model_tis)
alpha_tis <- coef(model_tis)

A_tis <- rep(alpha_tis[4], n)
B_tis <- rep(alpha_tis[2], n)
C_tis <- alpha_tis[1] * x + alpha_tis[3] * (x^2) - predict(model_tis)
D_tis <- B_tis^2 - 4 * A_tis * C_tis

# Safeguard against negative discriminants for physical root tracking
D_tis[D_tis < 0] <- 0

y_lower <- (-B_tis - sqrt(D_tis)) / (2 * A_tis)
y_upper <- (-B_tis + sqrt(D_tis)) / (2 * A_tis)
y_est <- ifelse(abs(y - y_lower) < abs(y - y_upper), y_lower, y_upper)

# 8. Evaluation Metrics
cor_root <- cor(y, y_est)
cat("Correlation (Estimated Y Root vs. Observed Y):", cor_root, "\n")

# 9. Visualization Setup (Optional Supplementary Export)
#plot(M$X, M$Y, pch = 16, col = rgb(1-ifelse(Col>0.15,0,Col),0,ifelse(Col>0.15,0,0.75+0.25*Col),ifelse(Col>0.15,0,0.5-0.5 * Col)),
#     xlim = c(a, b), ylim = c(c, d), xlab = "X", ylab = "Y",cex = 2)
#points(x, y, pch = 16, col = 1,cex = 2)
#points(x, y_est, pch = 16, col = 7)

