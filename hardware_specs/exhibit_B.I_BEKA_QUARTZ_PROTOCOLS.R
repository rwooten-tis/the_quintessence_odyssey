# ===================================================================== 
# Classification: PROPRIETARY // MORPHEME LABORATORY R&D
# Document Registry: ML-PROC-882-B (Advanced Materials Division)
# B.I. BEKA QUARTZ: PROCEDURAL TESTING PROTOCOLS
# Lead Researcher: Dr. Lyra Wakefield, Senior Materials Astrophysicist
# Subject: High-Thermal Phase Transformation and Successful Synthesis of Crystalline Beka Quartz (SiO2) Array T-11
# ===================================================================== 
set.seed(1125) 
windowsFonts("A" = windowsFont("Times New Roman")) 
n <- 100 

# Generating the True Thermal Ascent Profile (Celsius) 
temperature <- seq(20, 2000, length.out = n) 

# Modeling Phase Transition Volume Expansion (Non-Linear Hysteresis) 
alpha_to_beta_trigonal <- 25 + 0.05 * temperature 
hexagonal_tridymite    <- alpha_to_beta_trigonal + 5.2 * sin(0.01 * temperature) 
cristobalite_melt      <- hexagonal_tridymite + rnorm(n, 0, 1.5) 

# Inducing Omnidirectional Measurement Error (Thermal Bleed) 
temp_obs <- temperature + rnorm(n, 0, 0.5) 
vol_obs  <- cristobalite_melt + rnorm(n, 0, 0.2) 
unity <- rep(1, n) 

# FEY Structural Fit: Isolating the Invariant Volumetric Enthalpy Constant 
model_phase <- lm(unity ~ -1 + vol_obs + temp_obs) 
summary(model_phase) 
 
alpha <- coef(model_phase) 
temp_est <- (1 - alpha[1] * vol_obs)/alpha[2] 


plot(vol_obs, temp_obs, ylim=c(0,2000), pch=16, xlab="Volume", ylab="Temperature", family="A")
points(vol_obs, temp_est, pch=16, col=5)
abline(h = 1713, col="red")
text(60,1750,"T = 1713", col="red")
legend("topleft",legend =
         c(expression(bolditalic(T[obs])),expression(bolditalic(T[est]))),pch=16,col=c(1,5)) 

