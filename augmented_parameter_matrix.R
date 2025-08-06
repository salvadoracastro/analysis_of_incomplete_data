augmented_parameter_matrix <-
function (data, scaled = TRUE) 
{
    data <- as.matrix(data)
    data <- data[rowSums(!is.na(data)) > 0, ]
    for (j in seq_len(ncol(data))) {
        data[is.na(data[, j]), j] <- mean(data[, j], na.rm = TRUE)
    }
    X <- cbind(1, data)
    XtX <- t(X) %*% X
    swept <- SWEEP(XtX, 1)
    if (scaled) {
        n <- nrow(data)
        swept[-1, -1] <- swept[-1, -1]/n
        swept[1, 1] <- -1/n
    }
    labels <- c("(Intercept)", colnames(data))
    dimnames(swept) <- list(labels, labels)
    return(swept)
}
