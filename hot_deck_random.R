hot_deck_random <-
function (x) 
{
    if (!is.matrix(x) && !is.data.frame(x)) {
        stop("Input must be matrix or data frame")
    }
    imputed <- as.matrix(x)
    for (i in 1:ncol(x)) {
        missing <- is.na(x[, i])
        x_obs <- na.omit(x[, i])
        imputed[missing, i] <- sample(x_obs, sum(missing), replace = TRUE)
    }
    return(imputed)
}
