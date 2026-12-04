# ===================================================================== #
# TEMPORAL IMPLICIT STRUCTURES (TIS)
# 02_Lifted_Hilbert_Space_Risk_Vector.R
# ===================================================================== 

# Load 3D plotting engine for visual projection of the implicit manifold
library(scatterplot3d)

# =====================================================================
# 1. Environment Initialization & Simulation Setup
# =====================================================================

# Set pseudo-random seed to guarantee reproducibility of tracking errors
set.seed(202)

# Establish sample size for the coordinate fields
n_obs <- 250

# Generate latent true state variable (Volume) bounded across a real interval
vol_true <- runif(n_obs, 10, 50)

# Define ideal underlying physical law (Boyle's Law idealization: PV = K)
pres_true <- 200 / vol_true # Nonlinear baseline relationship

# Inject multi-directional tracking errors across coordinate fields
# Emulates independent additive Gaussian measurement noise per matrix dimension
vol_obs <- vol_true + rnorm(n_obs, mean = 0, sd = 1.2)
pres_obs <- pres_true + rnorm(n_obs, mean = 0, sd = 0.8)

# Compute observed interactive response matrix component (implicit cross-product feature)
pv_obs <- pres_obs * vol_obs

# =====================================================================
# 2. Estimate Multivariate Recovery via TIS Engine
# =====================================================================

# Construct the design matrix W from the multi-directional field elements
W <- cbind(vol_obs, pres_obs, pv_obs)

# Define the implicit unit target vector mapping the data to a shared unity hyperplane
unity <- rep(1, n_obs)

# Direct algebraic OLS solution resolving the linear parameters via normal equations
alpha_uma <- solve(t(W) %*% W) %*% t(W) %*% unity

# Or evaluate equivalently via standard linear modeling frame without intercept
model_uma <- lm(unity ~ -1 + vol_obs + pres_obs + pv_obs)
summary(model_uma)

# Extract estimated parameter coefficients for manifold construction
alpha_model_uma <- coef(model_uma)

# =====================================================================
# 3. Construct 3D Manifold Geometry & Visualization
# =====================================================================

# Generate uniform sequence ranges to construct the visualization evaluation grid
vol <- seq(10, 50, length.out = 100)
pres <- seq(0, 20, length.out = 100)

# Create a dense 2D spatial coordinate grid from vectors
M <- expand.grid(x = vol, y = pres)
V <- M$x
P <- M$y
m = length(V)
U <- rep(1, m)

# Evaluate the implicit model surface across the grid space
manifold <- alpha_model_uma[1] * V + alpha_model_uma[2] * P + alpha_model_uma[3] * P * V

# Calculate fitted values at the observed coordinate intersections
fitted_manifold <- alpha_model_uma[1] * vol_obs + alpha_model_uma[2] * pres_obs + alpha_model_uma[3] * pv_obs

# Compute absolute coordinate distance deviations from unity plane
diff <- abs(U - manifold)
hist(diff) # Plot distribution of geometric deviations

# Normalize distance metrics to scale transparency and color gradients [0, 1]
normalize <- function(X){ return((X - min(X))/(max(X) - min(X)))}
DIFF <- 1 - normalize(diff)

# Define dynamic color mappings based on proximity to the targeted unit structure
COL <- ifelse(fitted_manifold < 1, rgb(DIFF, 0, DIFF, DIFF), rgb(0, 0, DIFF, DIFF))
COL_proj <- ifelse(fitted_manifold < 1, rgb(DIFF, 0, DIFF, 0.1), rgb(0, 0, DIFF, 0.1))

# Initialize base 3D scatter plot displaying the calculated implicit manifold
S3D <- scatterplot3d(V, P, manifold, color = rgb(0, 0, 0.75, 0.05), pch = 16, xlim = c(0, 50))

# Project original unity target reference bounds
S3D$points3d(V, P, U, pch = 16, col = rgb(.5, 0, 0, 0.01))

# Plot observed sensor matrix states mapped directly onto the fitted manifold
S3D$points3d(vol_obs, pres_obs, fitted_manifold, pch = 16, col = COL)

# Generate visual coordinate wall projections (shadow paths) across fields
S3D$points3d(vol_obs, 20 + 0 * pres_obs, fitted_manifold, pch = 16, col = COL_proj)
S3D$points3d(0 * vol_obs, pres_obs, fitted_manifold, pch = 16, col = COL_proj)

# =====================================================================
# 4. Compute Hilbert Space Functional Norms (Sum of Squares)
# =====================================================================

# Resolve algebraic inverse equations to extract isolated variable estimates
vol_est <- (unity - alpha_uma[2] * pres_obs) / (alpha_uma[1] + alpha_uma[3] * pres_obs)
pres_est <- (unity - alpha_uma[1] * vol_obs) / (alpha_uma[2] + alpha_uma[3] * vol_obs)

# Establish coordinate centroids for total space variation normalization
mean_vol <- mean(vol_obs)
mean_pres <- mean(pres_obs)

# Decompose volume vector space variances into orthogonal norm components
sst_vol <- sum((vol_obs - mean_vol)^2) # Total variations
ssm_vol <- sum((vol_est - mean_vol)^2) # Manifold model variations
sse_vol <- sum((vol_obs - vol_est)^2) # Hilbert Space Risk Vector (residual variation)

# Decompose pressure vector space variances into orthogonal norm components
sst_pres <- sum((pres_obs - mean_pres)^2)
ssm_pres <- sum((pres_est - mean_pres)^2)
sse_pres <- sum((pres_obs - pres_est)^2)

# Aggregate systemic field components to define global tensor manifold norms
sst_manifold <- sst_vol + sst_pres
ssm_manifold <- ssm_vol + ssm_pres
sse_manifold <- sse_vol + sse_pres

# Highlight isolated coordinate estimations derived under individual variable closures
S3D$points3d(vol_est, pres_obs, fitted_manifold, pch = 16, col = 5)
S3D$points3d(vol_obs, pres_est, fitted_manifold, pch = 16, col = 6)

# Define rotational function to dynamically animate perspective fields (angle sweeping)
camera <- function(){
  A <- seq(60, 240, length.out = 100)
  camera_shot <- function(Ang){
    S3D <- scatterplot3d(V, P, manifold, color = rgb(0, 0, 0.75, 0.05), pch = 16, xlim = c(0, 50), angle = Ang)
    S3D$points3d(V, P, U, pch = 16, col = rgb(.5, 0, 0, 0.01))
    S3D$points3d(vol_obs, pres_obs, fitted_manifold, pch = 16, col = COL)
    S3D$points3d(vol_obs, 20 + 0 * pres_obs, fitted_manifold, pch = 16, col = COL_proj)
    S3D$points3d(0 * vol_obs, pres_obs, fitted_manifold, pch = 16, col = COL_proj)
    S3D$points3d(vol_est, pres_obs, fitted_manifold, pch = 16, col = 5)
    S3D$points3d(vol_obs, pres_est, fitted_manifold, pch = 16, col = 6)
  }
  for(i in 1:100){
    camera_shot(A[i])
    Sys.sleep(0.05) # Pause execution briefly to stabilize visual frame rate
  }
}
#camera()

# =====================================================================
# 5. Evaluate Refined Geometric Degree of Separation
# =====================================================================

# Apply Law of Cosines to inner-product vector norms to uncover the structural separation angle
degree_separation <- function(SSC, SSA, SSB){ 
  return(acos((SSA + SSB - SSC)/(2 * sqrt(SSA * SSB))) * 180 / pi)
}

# Execute angle derivations across isolated coordinate spaces and combined manifold
degree_separation(sst_vol, ssm_vol, sse_vol)
degree_separation(sst_pres, ssm_pres, sse_pres)
degree_separation(sst_manifold, ssm_manifold, sse_manifold)

# =====================================================================
# 6. Isolate Structural Plane Components to Derive Height Metric (h)
# =====================================================================

# Calculate the orthogonal geometric distance component extending out of the model sub-space
height_removed <- function(angle, hyp){ 
  return(hyp * tan(angle * pi / 180))
}

# Resolve structural height distance transformations across specific fields
angle_vol <- degree_separation(ssm_vol, sst_vol, sse_vol)
height_vol <- height_removed(angle_vol, sqrt(sse_vol))

angle_pres <- degree_separation(ssm_pres, sst_pres, sse_pres)
height_pres <- height_removed(angle_pres, sqrt(sse_pres))

angle_manifold <- degree_separation(ssm_manifold, sst_manifold, sse_manifold)
height_manifold <- height_removed(angle_manifold, sqrt(sse_manifold))

# =====================================================================
# 7. Output Report Metrics
# =====================================================================

# Formats and prints standard telemetry structures capturing orthogonality violations
print_report <- function(metric_measured, SSM, SSE, SST, angle_obs, height_obs){
  cat("=====================================================================\n")
  cat("REPORT: LIFTED HILBERT SPACE SEPARATION TENSOR METRICS\n")
  cat("For ", metric_measured, "\n")
  cat("=====================================================================\n")
  cat("Hilbert Model Field Norm (SSM): ", SSM, "\n")
  cat("Hilbert Risk Vector Norm (SSE): ", SSE, "\n")
  cat("Hilbert Total System Norm (SST): ", SST, "\n")
  cat("Refined Separation Angle (Deg): ", round(angle_obs, 4), "°\n")
  cat("Structural Height Distance (h): ", round(height_obs, 4), "\n")
  cat("\nConclusion: Deviation from 90° flags unmodeled system curvature.\n")
}

# Render final structural separation analysis metrics to console stream
print_report("Manifold", ssm_manifold, sse_manifold, sst_manifold, angle_manifold, height_manifold)
print_report("Volume", ssm_vol, sse_vol, sst_vol, angle_vol, height_vol)
print_report("Pressure", ssm_pres, sse_pres, sst_pres, angle_pres, height_pres)
