univariate_likelihood <-
function (x) 
{
    x <- as.matrix(x)
    x <- x[apply(x, 1, function(row) !all(is.na(row))), , drop = FALSE]
    n <- nrow(x)
    mu <- mean(x, na.rm = TRUE)
    sigma <- sd(x, na.rm = TRUE)
    L <- (1/sqrt(2 * pi * sigma^2)) * exp(-0.5 * (x[, 1] - mu)^2/sigma^2)
    return(matrix(L, ncol = 1))
}
