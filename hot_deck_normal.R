hot_deck_normal <-
function (x, n_samples = 1000) 
{
    if (!is.matrix(x) && !is.data.frame(x)) {
        stop("Input must be matrix or data frame")
    }
    imputed <- as.matrix(x)
    for (i in 1:ncol(x)) {
        missing <- is.na(x[, i])
        if (sum(missing) > 0) {
            x_obs <- na.omit(x[, i])
            dist <- rnorm(n_samples, mean = mean(x_obs), sd = sd(x_obs))
            imputed[missing, i] <- sample(dist, sum(missing), 
                replace = TRUE)
        }
    }
    return(imputed)
}
