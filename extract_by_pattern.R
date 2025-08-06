extract_by_pattern <-
function (data, pattern) 
{
    if (!is.matrix(data) && !is.data.frame(data)) {
        stop("Input data must be a matrix or data frame")
    }
    if (length(pattern) != ncol(data)) {
        stop("Pattern length must match number of columns in data")
    }
    data_mat <- as.matrix(data)
    if (!is.logical(pattern)) {
        pattern <- is.na(pattern)
    }
    matches <- apply(data_mat, 1, function(row) {
        all(is.na(row) == pattern)
    })
    result <- data_mat[matches, , drop = FALSE]
    result <- as.data.frame(result)
    return(result)
}
