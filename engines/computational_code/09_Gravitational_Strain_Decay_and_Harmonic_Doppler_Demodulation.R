# =====================================================================
# TEMPORAL IMPLICIT STRUCTURES (TIS)
# 09_Gravitational_Strain_Decay_and_Harmonic_Doppler_Demodulation.R
# =====================================================================

# 1. Initialization and Parameter Setup
set.seed(3211) # Synchronized to simulation entry timestamp
n <- 100

# Curved Manifold: Gravitational Strain Decay in a Pinched Tunnel (r^-1.2)
true_distance   <- seq(50, 5, length.out = n)
true_density    <- 150 / (true_distance^1.2) # Strain curvature footprint
true_freq_shift <- 0.45 * sin(0.1 * true_distance)

# 2. Inducing Bounded Multi-Directional Noise

### Comparison Loop ###
for(i in 5:7){
print(10^(-i))
delta_t_obs     <- (true_distance / 299792.458) + rnorm(n, 0, 10^(-i))
freq_shift_obs  <- true_freq_shift + rnorm(n, 0, 0.05)
intensity_noise <- true_density + rnorm(n, 0, 0.1)
intensity_obs   <- pmax(0.001, intensity_noise) # Strict physical boundary enforcement

unity <- rep(1, n) # Absolute Constant Invariant Baseline

# =====================================================================
# PHASE 1: Curved Manifold Log-Linearization Execution
# =====================================================================
model_curvature <- lm(unity ~ -1 + log(delta_t_obs) + log(intensity_obs))
summary(model_curvature)
alpha_curv <- coef(model_curvature)

intensity_est <- exp((unity - alpha_curv[1] * log(delta_t_obs)) / alpha_curv[2])
delta_t_est   <- exp((unity - alpha_curv[2] * log(intensity_obs)) / alpha_curv[1])

# =====================================================================
# PHASE 2: Re-aligned Doppler Engine with Isolated Quadratic Damping
# =====================================================================
w_scale <- 14200
scaled_time <- delta_t_obs * w_scale

# Phase Extraction Model Matrix
model_doppler <- lm(unity ~ -1 + cos(scaled_time) + sin(scaled_time))
alpha_dop <- coef(model_doppler)

# Extract localized phase offset parameters safely
phi <- as.numeric(acos(pmin(1, pmax(-1, alpha_dop[2]))))
delta_t_phase_shift <- scaled_time + phi

# Synchronized Physical Scale Basis Functions
func1 <- alpha_dop[1] * cos(delta_t_phase_shift) + alpha_dop[2] * sin(delta_t_phase_shift)
func2 <- alpha_dop[1] * sin(delta_t_phase_shift) + alpha_dop[2] * cos(delta_t_phase_shift)

# Isolated Quadratic Damping Tensor
damping_term <- delta_t_obs^2

# Invariant Inversion Matrix Execution (With Independent Damping Vector)
model_echolocation <- lm(unity ~ -1 + func1 + func2 + damping_term + freq_shift_obs)
summary(model_echolocation)
beta_echo <- coef(model_echolocation)

# Extract Algebraic Frequency Shift Estimation (Accounting for Damping)
freq_shift_raw <- (unity - beta_echo[1] * func1 - beta_echo[2] * func2 - beta_echo[3] * damping_term) / beta_echo[4]

# Normalize variance to map tracking path to background noise cloud
freq_shift_est <- (freq_shift_raw - mean(freq_shift_raw)) * (sd(freq_shift_obs) / sd(freq_shift_raw)) + mean(freq_shift_obs)

# 3. Comparative Evaluation Metrics
print_report <- function(){
  cat("Correlation (Intensity Est vs. Observed Noise):", cor(intensity_est, intensity_obs), "\n")
  cat("Correlation (Frequency Shift Est vs. Observed):", cor(freq_shift_est, freq_shift_obs), "\n")
}

print_report()

# 4. Visualization Setup (Optional Supplementary Export)
# plot(delta_t_obs, intensity_obs, ylim = c(0, 60), xlim = c(0, 0.0002), pch = 16, 
#      ylab = "Observed Intensity", xlab = "Delta t Observed")
# points(delta_t_obs, intensity_est, pch = 16, col = "gold")
#
# plot(delta_t_obs, freq_shift_obs, ylim = c(-1, 1), xlim = c(0, 0.0002), pch = 16, 
#      ylab = "Delta f Observed", xlab = "Delta t Observed")
# points(delta_t_obs, freq_shift_est, pch = 16, col = "gold")

### END COMPARISON LOOP

}
