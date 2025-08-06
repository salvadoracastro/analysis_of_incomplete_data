COV <-
function (X, na_action = c("listwise", "pairwise"), unbiased = TRUE) 
{
    if (!is.numeric(X) && !is.data.frame(X)) {
        stop("Input must be numeric matrix or data frame")
    }
    na_action <- match.arg(na_action)
    if (!exists("CSSCP")) {
        if (file.exists("CSSCP.R")) 
            source("CSSCP.R")
        else stop("CSSCP function not found")
    }
    X <- as.matrix(X)
    n <- nrow(X)
    if (n < 2) {
        warning("Insufficient observations (n < 2)")
        return(matrix(NA, ncol(X), ncol(X), dimnames = list(colnames(X), 
            colnames(X))))
    }
    denom <- if (unbiased) {
        if (na_action == "pairwise") {
            n_complete <- colSums(!is.na(X))
            outer(n_complete, n_complete, function(a, b) pmin(a, 
                b)) - 1
        }
        else {
            n - 1
        }
    }
    else {
        if (na_action == "pairwise") {
            n_complete <- colSums(!is.na(X))
            outer(n_complete, n_complete, function(a, b) pmin(a, 
                b))
        }
        else {
            n
        }
    }
    cov_mat <- CSSCP(X, na_action)/denom
    cov_mat <- (cov_mat + t(cov_mat))/2
    return(cov_mat)
}
