DET <-
function (S, tol = 1e-10) 
{
    if (!is.matrix(S) || !is.numeric(S)) {
        stop("Input must be a numeric matrix")
    }
    if (nrow(S) != ncol(S)) {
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
    A <- as.matrix(S)
    r <- ncol(A)
    if (r == 1) {
        return(as.numeric(A[1, 1]))
    }
    det_value <- A[1, 1]
    if (abs(det_value) < tol) {
        warning("Initial pivot is near zero - determinant may be unstable")
    }
    if (r > 1) {
        A_swept <- swp(A, 1)
        for (k in 2:r) {
            pivot <- A_swept[k, k]
            if (abs(pivot) < tol) {
                warning(sprintf("Near-zero pivot (%.2e) at position %d", 
                  pivot, k))
            }
            det_value <- det_value * pivot
            A_swept <- swp(A_swept, k)
        }
    }
    return(as.numeric(det_value))
}
