# =====================================================================
# TEMPORAL IMPLICIT STRUCTURES (TIS)
# 06_Spherical_Manifold_Recovery_and_SVD_Duality_Verification.R
# =====================================================================
library(scatterplot3d)
set.seed(42)

# 1. System Initialization & True Spherical Path
t <- seq(0, 4 * pi, length.out = 400)
R <- 5

x_true <- R * cos(t) * sin(t)
y_true <- R * sin(t) * sin(t)
z_true <- R * cos(t)

dx_dt <- R * cos(2 * t)
dy_dt <- R * sin(2 * t)
dz_dt <- -R * sin(t)

# 2. Frenet-Serret Frame Construction
Tnorm <- sqrt(dx_dt^2 + dy_dt^2 + dz_dt^2)
Tx <- dx_dt / Tnorm
Ty <- dy_dt / Tnorm
Tz <- dz_dt / Tnorm

dt <- t[2] - t[1]
dTx <- c((Tx[2] - Tx[1]) / dt, (Tx[3:length(Tx)] - Tx[1:(length(Tx)-2)]) / (2*dt), (Tx[length(Tx)] - Tx[length(Tx)-1]) / dt)
dTy <- c((Ty[2] - Ty[1]) / dt, (Ty[3:length(Ty)] - Ty[1:(length(Ty)-2)]) / (2*dt), (Ty[length(Tx)] - Ty[length(Tx)-1]) / dt)
dTz <- c((Tz[2] - Tz[1]) / dt, (Tz[3:length(Tz)] - Tz[1:(length(Tz)-2)]) / (2*dt), (Tz[length(Tx)] - Tz[length(Tx)-1]) / dt)

Nnorm <- sqrt(dTx^2 + dTy^2 + dTz^2)
Nx <- dTx / Nnorm
Ny <- dTy / Nnorm
Nz <- dTz / Nnorm

Bx <- Ty * Nz - Tz * Ny
By <- Tz * Nx - Tx * Nz
Bz <- Tx * Ny - Ty * Nx

# 3. Orthogonal Perturbation & Observation State
noise_n <- rnorm(length(t), mean = 0, sd = 0.3)
noise_b <- rnorm(length(t), mean = 0, sd = 0.3)

dx_pert <- noise_n * Nx + noise_b * Bx
dy_pert <- noise_n * Ny + noise_b * By
dz_pert <- noise_n * Nz + noise_b * Bz

x_obs <- x_true + dx_pert
y_obs <- y_true + dy_pert
z_obs <- z_true + dz_pert

# 4. Quadratic Matrix Extraction & SVD Duality Verification
unity <- rep(1, length(x_obs))
W <- cbind(x_obs, y_obs, z_obs, t)

alpha_ols <- solve(t(W) %*% W) %*% t(W) %*% unity

svd_decomp <- svd(W)
U <- svd_decomp$u
sigma <- svd_decomp$d
V <- svd_decomp$v

Sigma_inv <- diag(1 / sigma)
alpha_svd <- V %*% Sigma_inv %*% t(U) %*% unity

matrix_delta <- max(abs(alpha_ols - alpha_svd))
cat("Maximum Absolute Discrepancy between OLS and SVD:", format(matrix_delta, scientific = TRUE), "\n")
