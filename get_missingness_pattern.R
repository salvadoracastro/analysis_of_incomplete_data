get_missingness_pattern <-
function (data) 
{
    if (!exists("data") || !is.matrix(data) && !is.data.frame(data)) {
        stop("Input must be a matrix or data frame")
    }
    pattern_matrix <- ifelse(!is.na(data), 1, NA)
    unique_patterns <- unique(pattern_matrix)
    return(unique_patterns)
}
