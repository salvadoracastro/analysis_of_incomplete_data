CSSCP <-
function (X, na_action = c("listwise", "pairwise")) 
{
    if (!is.numeric(X) && !is.data.frame(X)) {
        stop("Input must be numeric matrix or data frame")
    }
    na_action <- match.arg(na_action)
    X <- as.matrix(X)
    X_centered <- scale(X, center = TRUE, scale = FALSE)
    if (na_action == "listwise") {
        comp_cases <- complete.cases(X_centered)
        X_centered <- X_centered[comp_cases, , drop = FALSE]
    }
    csscp <- crossprod(X_centered)
    dimnames(csscp) <- list(colnames(X), colnames(X))
    return(csscp)
}
