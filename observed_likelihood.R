observed_likelihood <-
function (x) 
{
    source("MEANS.R")
    source("COV.R")
    source("INV.R")
    source("DET.R")
    x <- as.matrix(x[apply(x, 1, function(x) {
        !all(is.na(x))
    }), ])
    n <- nrow(x)
    L <- matrix(NA, n, 1)
    index <- 1
    for (i in 1:n) {
        y <- as.matrix(x[i, ][!is.na(x[i, ])])
        z <- subset(x, select = !is.na(x[i, ]))
        k <- nrow(y)
        p <- ncol(y)
        M <- MEANS(z)
        S <- COV(z)
        D <- log(DET(S))
        L2P <- log(2 * pi)
        I <- INV(S)
        for (j in 1:p) {
            R <- as.matrix(y[, j] - M)
            L[index] <- -(k/2) * L2P - (1/2) * D - (1/2) * t(R) %*% 
                I %*% R
            index <- index + 1
        }
    }
    return(L)
}
