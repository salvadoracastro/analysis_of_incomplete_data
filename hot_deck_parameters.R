hot_deck_parameters <-
function (x, iterations = 1000) 
{
    if (!is.matrix(x) && !is.data.frame(x)) {
        stop("Input must be a matrix or data frame")
    }
    if (any(apply(x, 2, function(col) all(is.na(col))))) {
        warning("Some variables contain only missing values - results may be unreliable")
    }
    x <- as.matrix(x)
    n_vars <- ncol(x)
    standard_deviations <- matrix(NA, nrow = iterations, ncol = n_vars)
    means <- matrix(NA, nrow = iterations, ncol = n_vars)
    for (j in 1:iterations) {
        imputed <- x
        for (i in 1:n_vars) {
            missing <- is.na(x[, i])
            if (any(missing)) {
                x_obs <- x[!missing, i]
                n_missing <- sum(missing)
                imputed[missing, i] <- sample(x_obs, size = n_missing, 
                  replace = TRUE)
            }
        }
        means[j, ] <- colMeans(imputed)
        standard_deviations[j, ] <- apply(imputed, 2, sd)
    }
    parameters <- rbind(mean = colMeans(means), sd = colMeans(standard_deviations))
    colnames(parameters) <- colnames(x)
    return(parameters)
}
