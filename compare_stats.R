compare_stats <-
function (original, imputed) 
{
    original <- as.matrix(original)
    imputed <- as.matrix(imputed)
    if (is.null(colnames(original))) {
        colnames(original) <- paste0("V", 1:ncol(original))
    }
    stats <- data.frame(Variable = colnames(original), Original_Mean = apply(original, 
        2, mean, na.rm = TRUE), Imputed_Mean = apply(imputed, 
        2, mean, na.rm = TRUE), Original_SD = apply(original, 
        2, sd, na.rm = TRUE), Imputed_SD = apply(imputed, 2, 
        sd, na.rm = TRUE), Original_Median = apply(original, 
        2, median, na.rm = TRUE), Imputed_Median = apply(imputed, 
        2, median, na.rm = TRUE), N_Missing = colSums(is.na(original)), 
        row.names = NULL)
    stats$Mean_Diff <- stats$Imputed_Mean - stats$Original_Mean
    stats$SD_Diff <- stats$Imputed_SD - stats$Original_SD
    return(stats)
}
