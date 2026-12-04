# ===================================================================== 
# THERMODYNAMIC PHASE VECTOR: STRUCTURAL LATTICE COEFFICIENT     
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
unity    <- rep(1, n) 
# NRA Structural Fit: Isolating the Invariant Volumetric Enthalpy Constant 
model_phase <- lm(unity ~ -1 + vol_obs + temp_obs) 
summary(model_phase) 
36 
alpha <- coef(model_phase) 
temp_est <- (1 - alpha[1] * vol_obs)/alpha[2] 
plot(vol_obs,temp_obs,ylim=c(0,2000),pch=16,xlab="Volume",ylab="Temperature",family 
     =  "A") 
par(new=TRUE) 
plot(vol_obs,temp_est,ylim=c(0,2000),pch=16,xlab="Volume",ylab="Temperature",col=5,
     family =  "A") 
legend("topleft",legend=c(expression(temp[obs]),expression(temp[est])),pch=16,col=c(1,5))

       