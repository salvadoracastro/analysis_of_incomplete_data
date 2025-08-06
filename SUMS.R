SUMS <-
function (X, na.rm = TRUE) 
{
    original_names <- colnames(X)
    X <- data.matrix(X)
    if (na.rm) {
        X[is.na(X)] <- 0
    }
    else if (anyNA(X)) {
        has_na <- colSums(is.na(X)) > 0
    }
    n <- nrow(X)
    if (n == 0) {
        sums <- rep(NA_real_, ncol(X))
    }
    else {
        J <- matrix(1, nrow = 1, ncol = n)
        sums <- as.vector(J %*% X)
    }
    if (!na.rm && exists("has_na")) {
        sums[has_na] <- NA
    }
    names(sums) <- original_names
    sums <- setNames(sums, original_names)
    return(sums)
}
