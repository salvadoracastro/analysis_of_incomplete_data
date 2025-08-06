sufficient_statistics_matrix <-
function (A, na_action = c("mean", "omit")) 
{
    if (!is.matrix(A) && !is.data.frame(A)) {
        stop("Input must be a matrix or data frame")
    }
    na_action <- match.arg(na_action)
    X <- data.matrix(A)
    if (na_action == "omit") {
        X <- X[complete.cases(X), , drop = FALSE]
        if (nrow(X) == 0) 
            stop("No complete cases after NA removal")
    }
    else {
        na_count <- colSums(is.na(X))
        if (any(na_count > 0)) {
            warning(paste("Imputed NAs in columns:", paste(which(na_count > 
                0), collapse = ", ")))
            X <- apply(X, 2, function(x) {
                x[is.na(x)] <- mean(x, na.rm = TRUE)
                x
            })
        }
    }
    ONE_X <- cbind(1, X)
    stats_matrix <- t(ONE_X) %*% ONE_X
    varnames <- if (!is.null(colnames(A))) 
        colnames(A)
    else paste0("X", 1:ncol(A))
    dimnames(stats_matrix) <- list(c("Intercept", varnames), 
        c("Intercept", varnames))
    return(stats_matrix)
}
