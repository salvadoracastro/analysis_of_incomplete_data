EM <-
function (x, max_iter = 500, sig_digits = 4, tol = 9.9999999999999995e-07) 
{
    if (ncol(x) != 2) 
        stop("x must have exactly 2 columns.")
    if (any(is.na(x[, 1]))) 
        stop("Missing values are only allowed in the second column (Y).")
    x <- data.matrix(na.omit(x))
    data <- x
    na_mask <- is.na(data[, 2])
    data[na_mask, 2] <- mean(data[, 2], na.rm = TRUE)
    Sigma_prev <- matrix(0, 2, 2)
    Sigma_current <- round(cov(data), sig_digits)
    iter <- 0
    converged <- FALSE
    while (iter < max_iter && !converged) {
        iter <- iter + 1
        sumX <- sum(data[, 1])
        sumY <- sum(data[, 2])
        sumX2 <- sum(data[, 1]^2)
        sumY2 <- sum(data[, 2]^2)
        sumXY <- sum(data[, 1] * data[, 2])
        n <- nrow(data)
        meanX <- sumX/n
        meanY <- sumY/n
        varX <- (sumX2 - sumX^2/n)/n
        varY <- (sumY2 - sumY^2/n)/n
        covXY <- (sumXY - sumX * sumY/n)/n
        B1 <- covXY/varX
        B0 <- meanY - B1 * meanX
        SigmaYX <- varY - B1^2 * varX
        data[na_mask, 2] <- B0 + B1 * data[na_mask, 1]
        Y2_imputed <- data[na_mask, 2]^2 + SigmaYX
        Sigma_prev <- Sigma_current
        Sigma_current <- round(cov(data), sig_digits)
        cov_diff <- max(abs(Sigma_current - Sigma_prev))
        converged <- cov_diff < tol
    }
    list(convergence = paste("Converged in", iter, "iterations (tol =", 
        tol, ")"), imputations = round(data, 3), means = round(c(meanX, 
        meanY), 3), covariance = round(Sigma_current, 3))
}
