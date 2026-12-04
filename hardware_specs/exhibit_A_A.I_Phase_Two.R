# =========================================================================
# Classification: RESTRICTED OMEGA // CONTINUUM NAVIGATION REGULATOR
# Document Registry: WM-DATA-001-A (The Global Observatory Analytics Core)
# A.I. EFFECT OF WARPED TIME ON WAVE INTENSITY AND FREQUENCY
# Lead Investigator: Dr. Dyanne Miller, Lead Data Analyst & Principal AI Architect
# Subject: Phase One & Phase Two Integrated Realignment Matrix
# A.I.3
# =========================================================================

# 1. Define base reference parameters 
# We need an arbitrary base angular frequency (w0) because delta_t_obs is extremely small.
# Adjust w0 to scale with your simulation's geometric velocity grid.
w0 <- 50000 

# 2. Derive the dynamic Doppler-shifted frequency terms
# Based on the product-to-sum identity for your two-way wave bounce:
fast_carrier <- cos(w0 * delta_t_obs)
slow_envelope <- cos((w0 + freq_shift_obs) * delta_t_obs)

# 3. Execute the Transformed Linear Model Matrix with Doppler vectors
model_echolocation <- lm(unity_invariant ~ -1 + fast_carrier + slow_envelope + freq_shift_obs)
beta <- coef(model_echolocation)
summary(model_echolocation)

# 4. Extract the Doppler-Corrected Frequency Estimate
freq_shift_est <- (unity_invariant - beta[1]*fast_carrier - beta[2]*slow_envelope) / beta[3]

# 5. Render Output Graph
# Adjusted ylim dynamically to fit the true distribution limits of true_freq_shift (~ -0.5 to 0.5)
#jpeg(paste(getwd(),"Figure 1.2.jpg",sep=""))
plot(delta_t_obs, freq_shift_obs, ylim = c(-1, 1), xlim = c(0, 0.0002), pch = 16,
     xlab = expression(bolditalic(Delta*t[obs])), ylab = expression(bolditalic(f[obs])), family = "A")
points(delta_t_obs, freq_shift_est, col = 7, pch = 16)
legend("topright", legend = c("Observed Frequency", "Estimated Frequency"), pch = 16, col = c(1, 7))
#dev.off()
