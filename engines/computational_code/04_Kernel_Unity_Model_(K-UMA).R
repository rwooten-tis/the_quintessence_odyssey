# =====================================================================
# TEMPORAL IMPLICIT STRUCTURES (TIS)
# 04_Kernel_Unity_Model_(K-UMA).R
# =====================================================================
set.seed(42)
n <- 200
x <- seq(-3, 3, length.out = n)
y <- x^2 + rnorm(n, 0, 0.2)
X_data <- cbind(x, y)

# Radial Basis Function (RBF) Kernel Gram Matrix Construction
gamma_param <- 0.5
K_gram <- outer(1:n, 1:n, function(i, j) {
  exp(-gamma_param * rowSums((X_data[i, ] - X_data[j, ])^2))
})

# Kernel UMA Solution (K * alpha = 1) with Tikhonov regularization
unity <- rep(1, n)
alpha_kernel <- solve(K_gram + diag(1e-5, n)) %*% unity

print_report <- function(){
  cat("=====================================================================\n")
  cat("KERNEL NON-RESPONSE ANALYSIS (K-UMA) SUMMARY\n")
  cat("=====================================================================\n")
  cat("Dual Alpha Weight Vector Length:", length(alpha_kernel), "\n")
  cat("Mean Dual Weight Value:         ", mean(alpha_kernel), "\n")
  cat("=====================================================================\n")
}

print_report()