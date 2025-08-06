mean_imputation <-
function (Y) 
{
    Y <- as.data.frame(Y)
    imputed <- Y
    for (col in colnames(Y)) {
        imputed[[col]][is.na(Y[[col]])] <- mean(Y[[col]], na.rm = TRUE)
    }
    if (is.matrix(Y)) {
        return(as.matrix(imputed))
    }
    return(imputed)
}
