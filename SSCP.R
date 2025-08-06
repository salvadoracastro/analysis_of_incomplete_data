SSCP <-
function (Y, na_action = c("listwise", "pairwise"), center = FALSE) 
{
    if (!is.matrix(Y) && !is.data.frame(Y)) {
        stop("Input must be a matrix or data frame")
    }
    na_action <- match.arg(na_action)
    Y <- as.matrix(Y)
    if (na_action == "listwise") {
        comp_cases <- complete.cases(Y)
        Y <- Y[comp_cases, , drop = FALSE]
    }
    if (center) {
        Y <- scale(Y, center = TRUE, scale = FALSE)
    }
    sscp_matrix <- t(Y) %*% Y
    colnames(sscp_matrix) <- rownames(sscp_matrix) <- colnames(Y)
    return(sscp_matrix)
}
