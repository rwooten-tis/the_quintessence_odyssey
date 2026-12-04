# =====================================================================
# TEMPORAL IMPLICIT STRUCTURES (TIS)
# 12_3D_Helix_Manifold_Recovery.R
# =====================================================================

# 1. Environment Initialization & Parameters
library(scatterplot3d)
set.seed(42)

t <- seq(0, 4 * pi, length.out = 400)
R <- 3
c_helix <- 0.05

# 2. True Helical Path & Analytical Derivatives
x_true <- R * cos(t)
y_true <- R * sin(t)
z_true <- c_helix * t

dx_dt <- -R * sin(t)
dy_dt <-  R * cos(t)
dz_dt <- rep(c_helix, length(t))

# 3. Orthogonal Perturbation Engine (Normal & Binormal)
noise_n <- rnorm(length(t), mean = 0, sd = 0.3)
noise_b <- rnorm(length(t), mean = 0, sd = 0.3)

nx <- -cos(t); ny <- -sin(t); nz <- 0
bx <-  sin(t); by <- -cos(t); bz <- 0 

dx_pert <- noise_n * nx + noise_b * bx
dy_pert <- noise_n * ny + noise_b * by
dz_pert <- noise_n * nz + noise_b * bz

# Orthogonality Verification Check
ortho_check_3d <- (dx_dt * dx_pert) + (dy_dt * dy_pert) + (dz_dt * dz_pert)
cat("Max deviation from 3D orthogonality check:", max(abs(ortho_check_3d)), "\n")

# 4. Observed Trajectory State
x_obs <- x_true + dx_pert
y_obs <- y_true + dy_pert
z_obs <- z_true + dz_pert

# 5. Implicit Structure & Coordinate Reconstruction Model
n <- length(x_obs)
unity <- rep(1, n)

model <- lm(t ~ -1 + x_obs + y_obs + z_obs)
summary(model)
alpha <- coef(model)

x_est <- (predict(model) - alpha[2] * y_obs - alpha[3] * z_obs) / alpha[1]
y_est <- (predict(model) - alpha[1] * x_obs - alpha[3] * z_obs) / alpha[2]
z_est <- (predict(model) - alpha[2] * y_obs - alpha[1] * x_obs) / alpha[3]

# 6. Visualization Setup (Optional Export)
# s3d <- scatterplot3d(x_obs, y_obs, z_obs, color = 1, pch = 16, cex.symbols = 0.6,
#                      main = "3D Manifold (Helix) with Orthogonal Perturbations",
#                      xlab = "X", ylab = "Y", zlab = "Z")
# s3d$points3d(x_true, y_true, z_true, col = 5, type = "l", lwd = 2)
# s3d$points3d(x_true, y_true, z_est, col = "gold")
 