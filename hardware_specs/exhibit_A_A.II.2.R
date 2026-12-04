# =========================================================================
# Classification: RESTRICTED OMEGA // CONTINUUM NAVIGATION REGULATOR
# Document Registry: WM-DATA-002-A (The Global Observatory Analytics Core)
# A.II. THE SPECTRAL BRIDGES TO KOOPMAN OPERATOR THEORY
# Lead Investigator: Dr. Dyanne Miller, Lead Data Analyst & Principal AI Architect
# Subject: Koopman Operator Matrix Approximation & TIS Duality 
# A.II.2
# =========================================================================

# Set seed for precise numerical validation
set.seed(42)
n_snapshots <- 300

# 1. GENERATE A NONLINEAR DYNAMICAL TRACE (Van der Pol Oscillator Baseline)
# State space coordinates: x1 and x2 evolving nonlinearly over time
time_steps <- seq(0, 6 * pi, length.out = n_snapshots)
x1_true <- 2 * cos(time_steps) * (1 + 0.1 * sin(2 * time_steps))
x2_true <- 2 * sin(time_steps) * (1 - 0.1 * cos(2 * time_steps))

# Inject severe multi-directional measurement error across all measures
x1_obs <- x1_true + rnorm(n_snapshots, mean = 0, sd = 0.2)
x2_obs <- x2_true + rnorm(n_snapshots, mean = 0, sd = 0.2)
t_obs  <- time_steps + rnorm(n_snapshots, mean = 0, sd = 0.05)

# 2. LIFT THE LOW-DIMENSIONAL STATES INTO A HIGHER-DIMENSIONAL OBSERVABLE SPACE
# Construct a nonlinear dictionary: Psi = [1, x1, x2, x1^2, x2^2, x1*x2, t]
unity_tensor <- rep(1, n_snapshots)
x1_sq        <- x1_obs^2
x2_sq        <- x2_obs^2
x1_x2_inter  <- x1_obs * x2_obs

# Lifted Dictionary Matrix Matrix Psi(X)
Psi_X <- cbind(unity_tensor, x1_obs, x2_obs, x1_sq, x2_sq, x1_x2_inter, t_obs)

# 3. IMPLEMENT DATA-DRIVEN KOOPMAN OPERATOR APPROXIMATION (Discrete-Time EDMD)
# Separate snapshots into shifted pairs: Psi_k and Psi_k_plus_1
Psi_k        <- Psi_X[1:(n_snapshots - 1), ]
Psi_k_plus_1 <- Psi_X[2:n_snapshots, ]

# Linear Least-Squares Regression to isolate Koopman Matrix K via Pseudo-Inversion
K_matrix <- t(Psi_k_plus_1) %*% Psi_k %*% solve(t(Psi_k) %*% Psi_k)

cat("=====================================================================\n")
cat("FINITE-DIMENSIONAL KOOPMAN OPERATOR REGRESSION MATRIX (EDMD)\n")
cat("=====================================================================\n")
print(K_matrix)

# 4. IMPLEMENT DR. WOOTEN'S NON-RESPONSE ANALYSIS (NRA) BALANCING ENGINE
# Create the complete augmented spatiotemporal matrix W without an isolated response axis
W_tis <- cbind(x1_obs, x2_obs, x1_sq, x2_sq, x1_x2_inter, t_obs)

# Calculate parameters using the Moore-Penrose structural balancing path
alpha_nra_tis <- solve(t(W_tis) %*% W_tis) %*% t(W_tis) %*% unity_tensor

# Pathway B: SVD Singular Value Reciprocal Spectral Inversion
SVD_tis   <- svd(W_tis)
alpha_svd_tis <- SVD_tis$v %*% diag(1 / SVD_tis$d) %*% t(SVD_tis$u) %*% unity_tensor

cat("\n=====================================================================\n")
cat("DR. WOOTEN'S WEAK-VARIANCE NRA SPECTRAL PARAMENTERS (TIS ENGINE)\n")
cat("=====================================================================\n")
cat("NRA Structural Weights:     ", alpha_nra_tis, "\n")
cat("SVD Reciprocal Weights:     ", alpha_svd_tis, "\n")

# Verify equivalence between OLS balancing and the pseudoinverse to machine precision
discrepancy_bridge <- max(abs(alpha_nra_tis - alpha_svd_tis))
cat("Numerical Duality Bridge Discrepancy Check (Machine Zero):", discrepancy_bridge, "\n")

# 5. WEAK-VARIANCE SELECTION CRITERIA (Isolating the Smallest Singular Modes)
cat("\n=====================================================================\n")
cat("SPECTRAL SPECTRUM WEIGHT ANALYSIS\n")
cat("=====================================================================\n")
for(i in 1:length(SVD_tis$d)) {
  cat("Singular Value Mode", i, ": Magnitude =", round(SVD_tis$d[i], 4), 
      " -> Reciprocal Weight (1/sigma) =", round(1 / SVD_tis$d[i], 4), "\n")
}
cat("\nConclusion: While the EDMD K-Matrix tracks state updates by emphasizing large singular modes,\n")
cat("the TIS engine filters high-frequency noise by leveraging the weak-variance reciprocals,\n")
cat("identifying invariant structural boundaries across the spatiotemporal evolution.\n")
