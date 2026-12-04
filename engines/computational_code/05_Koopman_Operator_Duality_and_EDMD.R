# =====================================================================
# TEMPORAL IMPLICIT STRUCTURES (TIS)
# 05_Koopman_Operator_Duality_and_EDMD.R
# =====================================================================
set.seed(42)
n_snapshots <- 300
time_steps <- seq(0, 6 * pi, length.out = n_snapshots)

# 1. Dynamical Trace Generation (Van der Pol Oscillator)
x1_true <- 2 * cos(time_steps) * (1 + 0.1 * sin(2 * time_steps))
x2_true <- 2 * sin(time_steps) * (1 - 0.1 * cos(2 * time_steps))

x1_obs <- x1_true + rnorm(n_snapshots, mean = 0, sd = 0.2)
x2_obs <- x2_true + rnorm(n_snapshots, mean = 0, sd = 0.2)
t_obs  <- time_steps + rnorm(n_snapshots, mean = 0, sd = 0.05)

# 2. Lift States into Higher-Dimensional Observable Dictionary
unity  <- rep(1, n_snapshots)
x1_sq         <- x1_obs^2
x2_sq         <- x2_obs^2
x1_x2_inter   <- x1_obs * x2_obs
Psi_X <- cbind(unity, x1_obs, x2_obs, x1_sq, x2_sq, x1_x2_inter, t_obs)

# 3. Discrete-Time EDMD Approximation
Psi_k        <- Psi_X[1:(n_snapshots - 1), ]
Psi_k_plus_1 <- Psi_X[2:n_snapshots, ]
K_matrix <- t(Psi_k_plus_1) %*% Psi_k %*% solve(t(Psi_k) %*% Psi_k)

# 4. TIS Non-Response Analysis (UMA) & SVD Duality Engine
W_tis <- cbind(x1_obs, x2_obs, x1_sq, x2_sq, x1_x2_inter, t_obs)
alpha_uma_tis <- solve(t(W_tis) %*% W_tis) %*% t(W_tis) %*% unity
SVD_tis       <- svd(W_tis)
alpha_svd_tis <- SVD_tis$v %*% diag(1 / SVD_tis$d) %*% t(SVD_tis$u) %*% unity

print_report <- function(){
  cat("=====================================================================\n")
  cat("FINITE-DIMENSIONAL KOOPMAN OPERATOR MATRIX (EDMD)\n")
  cat("=====================================================================\n")
  print(round(K_matrix,6)) 
  cat("\n=====================================================================\n")
  cat("WEAK-VARIANCE UMA SPECTRAL PARAMETERS (TIS ENGINE)\n")
  cat("=====================================================================\n")
  cat("UMA Structural Weights:     ", paste(round(alpha_uma_tis, 4), collapse = ", "), "\n")
  cat("SVD Reciprocal Weights:     ", paste(round(alpha_svd_tis, 4), collapse = ", "), "\n")
  cat("Numerical Duality Discrepancy:", max(abs(alpha_uma_tis - alpha_svd_tis)), "\n")
}

print_report()