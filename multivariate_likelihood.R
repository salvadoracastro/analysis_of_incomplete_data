multivariate_likelihood <-
function (A) 
{
    source("MEANS.R")
    source("COV.R")
    source("INV.R")
    source("DET.R")
    source("CSSCP.R")
    A <- as.matrix(A)
    n <- nrow(A)
    k <- ncol(A)
    S <- COV(A)
    mu <- MEANS(A)
    R <- sweep(A, 2, mu)
    S_inv <- INV(S)
    log_det_S <- log(DET(S))
    L <- numeric(n)
    for (i in 1:n) {
        dist <- t(R[i, ]) %*% S_inv %*% R[i, ]
        L[i] <- -0.5 * (k * log(2 * pi) + log_det_S + dist)
    }
    return(matrix(L, ncol = 1))
}
