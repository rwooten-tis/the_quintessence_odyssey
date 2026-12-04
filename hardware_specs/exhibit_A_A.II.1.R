# =========================================================================
# Classification: RESTRICTED OMEGA // CONTINUUM NAVIGATION REGULATOR
# Document Registry: WM-DATA-002-A (The Global Observatory Analytics Core)
# A.II. THE SPECTRAL BRIDGES TO KOOPMAN OPERATOR THEORY
# Lead Investigator: Dr. Dyanne Miller, Lead Data Analyst & Principal AI Architect
# Subject: Koopman Operator Matrix Approximation & TIS Duality 
# A.II.1 
# =========================================================================
# --- Localized Helix Trajectory State Simulation Data Vector ---
t <- seq(0, 4 * pi, length.out = 100)
x <- cos(t)
y <- sin(t)
X1 <- rbind(x[1:99], y[1:99])
X2 <- rbind(x[2:100], y[2:100])
# Compute a basic discrete Koopman proxy matrix via OLS: K = X2 %*% pseudoinverse(X1)
K <- X2 %*% t(X1) %*% solve(X1 %*% t(X1))
# ---------------------------------------------------------------

# 1. Compute Eigen-decomposition of the Helical Koopman Matrix
koopman_decomp <- eigen(K)
eigenvalues <- koopman_decomp$values

# 2. Define Time-Step Size (Delta t) from original sequence
dt <- t[2] - t[1]

# 3. Convert Discrete Eigenvalues to Continuous-Time Eigenvalues (Frequencies)
# continuous_lambda = ln(discrete_lambda) / dt
continuous_eigenvalues <- log(eigenvalues) / dt

# Extract the frequency components (imaginary parts)
recovered_frequencies <- Im(continuous_eigenvalues)
damping_factors <- Re(continuous_eigenvalues)

# 4. Calculate True Analytical Frequency
# The true helix path completes 2 full rotations over 4*pi time (frequency omega = 1)
true_frequency <- 1.0

# 5. Filter for the Dominant Oscillating/Rotational Mode
# We look for the non-zero frequency paired with a near-zero damping factor (stable orbit)
oscillating_indices <- which(abs(recovered_frequencies) > 1e-3 & abs(damping_factors) < 0.5)
primary_recovered_freq <- max(abs(recovered_frequencies[oscillating_indices]))

# Print Spectral Report
cat("=== KOOPMAN SPECTRAL REPORT ===\n")
cat(sprintf("True Analytical Frequency:  %.4f rad/s\n", true_frequency))
cat(sprintf("Recovered Koopman Frequency: %.4f rad/s\n", primary_recovered_freq))
cat(sprintf("Frequency Estimation Error:  %.4e\n\n", abs(true_frequency - primary_recovered_freq)))

# 6. Plot the Koopman Eigenvalues relative to the Unit Circle
theta <- seq(0, 2 * pi, length.out = 200)
plot(cos(theta), sin(theta), type = "l", col = "gray", lty = 2, asp = 1,
     main = "Koopman Discrete Eigenvalues vs. Unit Circle",
     xlab = "Real Part", ylab = "Imaginary Part")
abline(h = 0, v = 0, col = "lightgray")
points(Re(eigenvalues), Im(eigenvalues), col = "firebrick", pch = 19, cex = 1.5)
