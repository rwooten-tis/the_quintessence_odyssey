# =====================================================================
# TEMPORAL IMPLICIT STRUCTURES (TIS)
# 01_Closeness_True_State_Validation.R
# =====================================================================

# --- 0. Functional Code

setwd("E:\\Research\\TIS")
create_file <- function(string){ return(paste(getwd(),"\\",string,".jpg",sep=""))}
publishJPG <- function(string, code){
  file_name <- create_file(string)
  jpeg(file_name,width=4000,height=2500,res=300)
  code
  dev.off()
}

# --- 1. Environment Initialization & True State Generation ---
windowsFonts("A" = windowsFont("Times New Roman"))
set.seed(5)
n <- 100
common_sequencer <- seq(0, 1, length.out = n)
x_true <- 5 + 2 * exp(-0.5 * common_sequencer)
y_true <- 7 + 10 * sqrt(common_sequencer)

# Generate baseline graphic handle
#publishJPG("001_true_state_closeness",{

plot(x_true, y_true, pch = 16, main = "Manifold Geometry: True State Validation",
     xlab = expression(bolditalic(x[true])),ylab = expression(bolditalic(y[true])),
     family="A",cex=2)
legend("topright",legend = c("True Values","Standard Regression: Simple Linear","Standard Regression: Second Order Polynomial",
                             "Unity Model: Simple Linear", "Unity Model: Interactive", "Unity Model: Second Order (Conic Section)"),
       col = c(1,3,4,5,6,7),pch=16)

# --- 2. Classical Explicit Formulations (Directional Baseline) ---
model_sr_true_1 <- lm(y_true ~ x_true)
y_sr_est_1      <- predict(model_sr_true_1)
points(x_true, y_sr_est_1, col = 3, lwd = 2)

model_sr_true_2 <- lm(y_true ~ x_true + I(x_true^2))
y_sr_est_2      <- predict(model_sr_true_2)
points(x_true, y_sr_est_2, col = 4, lwd = 2)

# --- 3. Modeling Unity / Unity Model Formulations (Symmetric Fields) ---
unity <- rep(1, n)

# Model 1: Bivariate First-Order Linear Unity Model
model_unity_true_1 <- lm(unity ~ -1 + x_true + y_true)
alpha_1       <- coef(model_unity_true_1)
y_um_est_1    <- (unity - alpha_1[1] * x_true) / alpha_1[2]
points(x_true, y_um_est_1, col = 5, lwd = 2)

# Model 2: Bivariate First-Order Interactive Unity Model
model_unity_true_2 <- lm(unity ~ -1 + x_true + y_true + I(x_true * y_true))
alpha_2       <- coef(model_unity_true_2)
y_um_est_2    <- (unity - alpha_2[1] * x_true) / (alpha_2[2] + alpha_2[3] * x_true)
points(x_true, y_um_est_2, col = 6, lwd = 2)

# Model 3: Bivariate Second-Order Full Quadratic Manifold
model_unity_true_3 <- lm(unity ~ -1 + x_true + y_true + I(x_true^2) + I(y_true^2) + x_true:y_true)
alpha_3       <- coef(model_unity_true_3)

# Extract and map roots safely aligning with R's alphabetic matrix reordering
A <- rep(alpha_3[4], n)                        # Coefficient of y^2
B <- rep(alpha_3[2], n) + alpha_3[5] * x_true   # Coefficients containing y
C <- alpha_3[1] * x_true + alpha_3[3] * x_true^2 - unity # Independent terms

D <- B^2 - 4 * A * C
D_safe <- pmax(D, 0) # Protection parameter intercepting edge anomalies

y_um_lower <- (-B - sqrt(D_safe)) / (2 * A)
y_um_upper <- (-B + sqrt(D_safe)) / (2 * A)

# Evaluate root extraction against the true latent control field
y_um_est_3 <- ifelse(abs(y_true - y_um_lower) < abs(y_true - y_um_upper), y_um_lower, y_um_upper)
points(x_true, y_um_est_3, col = 7, lwd = 2, pch = 16)
#})
# --- 4. Report Execution Architecture ---
print_report <- function() {
  cat("=====================================================================\n")
  cat("               TEMPORAL IMPLICIT STRUCTURES: BASELINE REPORT         \n")
  cat("=====================================================================\n")
  cat("Observations (n):", n, "\n")
  cat("Geometric profile: Curvilinear (Decaying Exponential vs. Square Root)\n")
  cat("=====================================================================\n\n")
  
  cat("Standard Regression Analysis (SRA) - Simple Linear Model:\n")
  cat("\tFormula : y = b_0 + b_1 * x\n")
  cat("\tCorrelation (y_true, y_est):", round(cor(y_true, y_sr_est_1), 7), "\n\n")
  
  cat("Standard Regression Analysis (SRA) - Second-Order Polynomial:\n")
  cat("\tFormula : y = b_0 + b_1 * x + b_2 * x^2\n")
  cat("\tCorrelation (y_true, y_est):", round(cor(y_true, y_sr_est_2), 7), "\n\n")
  
  cat("Unity Modeling Analysis (UMA) - Linear Unity Model:\n")
  cat("\tFormula : 1 = a_1 * x + a_2 * y\n")
  cat("\tCorrelation (y_true, y_est):", round(cor(y_true, y_um_est_1), 7), "\n\n")
  
  cat("Unity Modeling Analysis (UMA) - Interactive Unity Model:\n")
  cat("\tFormula : 1 = a_1 * x + a_2 * y + a_3 * x * y\n")
  cat("\tCorrelation (y_true, y_est):", round(cor(y_true, y_um_est_2), 7), "\n\n")
  
  cat("Unity Modeling Analysis (UMA) - Full Second-Order Manifold:\n")
  cat("\tFormula : 1 = a_1 * x + a_2 * y + a_3 * x^2 + a_4 * y^2 + a_5 * x * y\n")
  cat("\tCorrelation (y_true, y_est):", round(cor(y_true, y_um_est_3), 7), "\n")
  cat("=====================================================================\n")
}

print_report()


camera <- function(){
  snap_shot <- function(step){
    plot(x_true[step:(101-step)], y_true[step:(101-step)], pch = 16, main = "Manifold Geometry: True State Validation",
         xlab = expression(bolditalic(x[true])),ylab = expression(bolditalic(y[true])),
         family="A",cex=2)
    points(x_true, y_sr_est_1, col = 3, lwd = 2)
    points(x_true, y_sr_est_2, col = 4, lwd = 2)
    points(x_true, y_um_est_1, col = 5, lwd = 2)
    points(x_true, y_um_est_2, col = 6, lwd = 2)
    points(x_true, y_um_est_3, col = 7, lwd = 2, pch = 16)
        legend("topright",legend = c("True Values","Standard Regression: Simple Linear","Standard Regression: Second Order Polynomial",
                                 "Unity Model: Simple Linear", "Unity Model: Interactive", "Unity Model: Second Order (Conic Section)"),
           col = c(1,3,4,5,6,7),pch=16)
  }
  for(i in 1:30){
    snap_shot(i)
    Sys.sleep(0.1)
  }
}

camera()
