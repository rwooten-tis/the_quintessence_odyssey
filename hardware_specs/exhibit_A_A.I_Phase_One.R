# =====================================================================
# Classification: RESTRICTED OMEGA // CONTINUUM NAVIGATION REGULATOR
# Document Registry: WM-DATA-001-A (The Global Observatory Analytics Core)
# A.I. EFFECT OF WARPED TIME ON WAVE INTENSITY AND FREQUENCY
# Lead Investigator: Dr. Dyanne Miller, Lead Data Analyst & Principal AI Architect
# Subject: Phase One & Phase Two Integrated Realignment Matrix
# =====================================================================
library(scatterplot3d)
library(jpeg)
windowsFonts("A" = windowsFont("Times New Roman"))
set.seed(3211) # Synchronized to Slip Zone Entry Timestamp
n <- 100

# 1. Curved Manifold: Gravitational Strain Decay in a Pinched Tunnel (r^-1.2)
true_distance   <- seq(50, 5, length.out = n)
true_density    <- 150 / (true_distance^1.2) # Strain curvature footprint (Idea 2)
true_freq_shift <- 0.45 * sin(0.1 * true_distance)

# 2. Inducing Noise Bounded Strictly within Positive Spatial Measures
delta_t_obs     <- (true_distance / 299792.458) + rnorm(n, 0, 0.00001)
freq_shift_obs  <- true_freq_shift + rnorm(n, 0, 0.05)

# Applying a tight standard error and lower-bound to guarantee positive measures
intensity_obs <- true_density + rnorm(n, 0, 0.5)

unity_invariant <- rep(1, n) # Absolute Constant Invariant Baseline

# ---------------------------------------------------------------------
# STEP 1: Execute Transformed Linear Model Matrix
# ---------------------------------------------------------------------
# Phase 1
model_curvature <- lm(unity_invariant ~ -1 + log(delta_t_obs) + log(intensity_obs))
summary(model_curvature)
alpha <- coef(model_curvature)

intensity_est <- exp((unity_invariant - alpha[1]*log(delta_t_obs))/alpha[2])

cor(intensity_obs,intensity_est)

plot(delta_t_obs,intensity_obs,ylim = c(0,60),xlim=c(0,0.0002),pch=16,ylab=expression(bolditalic(I[obs])),xlab=expression(bolditalic(Delta*t[obs])),family="A")
points(delta_t_obs,intensity_est,pch=16,col=7)
legend("topright",legend = c("Observed Intensity","Estimated Intensity"),pch=16,col=c(1,7))

