# =====================================================================
# TEMPORAL IMPLICIT STRUCTURES (TIS)
# 07_Empirical_Validation_Boyles_1662_Gas_Law_Dataset.R
# Source: https://web.lemoyne.edu/giunta/classicalcs/boyleform.html
# =====================================================================

# 1. Load and Inspect Data
# Replace with the appropriate file path or URL for your environment
data <- read.csv("Boyle.csv")
summary(data)
n <- nrow(data)

# Extract variables and interaction terms
pressure <- data$Pressure
volume <- data$Volume
pres_vol <- pressure * volume
p2 <- pressure^2
v2 <- volume^2
excess_pres <- data$Excess.Pressure
ex_pres_vol <- excess_pres * volume

# 2. Standard Regression Analysis (SRA)
model_sra_linear <- lm(pressure ~ volume)
summary(model_sra)
pres_est_sra_linear <- predict(model_sra_linear)

model_sra_inverse <- lm(pressure ~ I(1 / volume))
summary(model_sra)
pres_est_sra_inverse <- predict(model_sra_inverse)

# 3. Spatiotemporal Unity Model Analysis (UMA)
unity <- rep(1, n)

model_linear_uma <- lm(unity ~ -1 + pressure + volume)
summary(model_linear_uma)
alpha <- coef(model_linear_uma)
pres_est_linear_uma <- (unity - alpha[2]*volume)/alpha[1]

model_interactive <- lm(unity ~ -1 + pressure + volume + pres_vol)
summary(model_interactive)

alpha <- coef(model_interactive)
pres_est_interactive_uma <- (unity - alpha[2] * volume) / (alpha[1] + alpha[3] * volume)

# 4. 
model_Q <- lm(unity ~ -1 + pressure + volume + pres_vol + p2 + v2)
summary(model_Q)
alpha <- coef(model_Q)
A <- rep(alpha[4],n)
B <- alpha[1] +  alpha[3]*volume
C <- alpha[2] * volume + alpha[5] * v2 - unity
D <- B^2 - 4*A*C
length(D[D<0])
lower <- (-B - sqrt(D))/(2*A)
upper <- (-B + sqrt(D))/(2*A)
pres_est_Q <- ifelse(abs(pressure - lower) < abs(pressure - upper),lower,upper)



# 5. Comparative Evaluation Metrics
cor_linear <- cor(pressure, pres_est_linear_uma)
cor_interactive <- cor(pressure, pres_est_interactive_uma)
cor_Q <- cor(pressure, pres_est_Q)
cor_sra_linear <- cor(pressure, pres_est_sra_linear)
cor_sra_inverse <- cor(pressure, pres_est_sra_inverse)

sse_linear <- sum((pressure - pres_est_linear_uma)^2)
sse_interactive <- sum((pressure - pres_est_interactive_uma)^2)
sse_Q <- sum((pressure - pres_est_Q)^2)
sse_sra_linear <- sum((pressure - pres_est_sra_linear)^2)
sse_sra_inverse <- sum((pressure - pres_est_sra_inverse)^2)



print_report <- function(){
  cat("Correlation (UMA Linear Estimate vs. Observed Pressure):", cor_linear, "\n")
  cat("Correlation (UMA Interactive Estimate vs. Observed Pressure):", cor_interactive, "\n")
  cat("Correlation (UMA Quadratic Estimate vs. Observed Pressure):", cor_Q, "\n")
  cat("Correlation (SRA Linear Prediction vs. Observed Pressure):", cor_sra_linear, "\n")
  cat("Correlation (SRA Inverse Prediction vs. Observed Pressure):", cor_sra_inverse, "\n")
  cat("==================================================\n")
  cat("SSE_UMA Linear", sse_linear,"\n")
  cat("SSE_UMA Interactive", sse_interactive,"\n")
  cat("SSE_UMA Quadratic", sse_Q,"\n")
  cat("SSE_SRA Linear", sse_sra_linear,"\n")
  cat("SSE_SRA Inverse", sse_sra_inverse,"\n")
  
}

print_report()

# 5. Visualization Setup (Optional Supplementary Export)
# plot(volume, pressure, ylim = c(0, 120), pch = 16, col = 1, cex = 2, 
#      xlab = "Volume", ylab = "Pressure")
# points(volume, pres_est, pch = 16, col = 6, cex = 1.25)
# points(volume, predict(model_sra), pch = 16, col = 5, cex = 0.75)
# legend("topright", legend = c("Observed", "UMA Estimate", "SRA Prediction"), 
#        pch = 16, col = c(1, 6, 5))
