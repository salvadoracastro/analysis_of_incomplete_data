MEANS <-
function (X, na.rm = TRUE) 
{
    original_names <- colnames(X)
    X <- as.matrix(X)
    if (na.rm) {
        n_valid <- colSums(!is.na(X))
        X[is.na(X)] <- 0
    }
    else {
        has_na <- colSums(is.na(X)) > 0
        n_valid <- nrow(X) - colSums(is.na(X))
        n_valid[has_na] <- NA
    }
    n <- nrow(X)
    J <- matrix(1, nrow = 1, ncol = n)
    means <- (J %*% X)/n
    if (na.rm) {
        adj <- matrix(n/n_valid, nrow = 1)
        means <- means * adj
    }
    result <- as.numeric(means)
    names(result) <- original_names
    return(result)
}
