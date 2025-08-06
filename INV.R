INV <-
function (A, tol = 1e-10) 
{
    if (!is.matrix(A) || !is.numeric(A)) {
        stop("Input must be a numeric matrix")
    }
    if (nrow(A) != ncol(A)) {
        stop("Matrix must be square")
    }
    if (!exists("swp")) {
        if (file.exists("swp.R")) {
            source("swp.R")
        }
        else {
            stop("swp.R not found in working directory")
        }
    }
    A0 <- as.matrix(A)
    r <- ncol(A0)
    orig_names <- dimnames(A0)
    if (det(A0) < tol) {
        warning("Matrix is nearly singular - results may be numerically unstable")
    }
    for (k in 1:r) {
        pivot <- A0[k, k]
        if (abs(pivot) < tol) {
            stop(sprintf("Near-zero pivot (%.2e) at position %d", 
                pivot, k))
        }
        A0 <- swp(A0, k)
    }
    dimnames(A0) <- orig_names
    return(A0)
}
