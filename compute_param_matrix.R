compute_param_matrix <-
function (data, scaled = TRUE) 
{
    if (!is.matrix(data) && !is.data.frame(data)) 
        stop("Input must be a matrix or data frame")
    data <- as.matrix(data)
    data <- data[rowSums(is.na(data)) < ncol(data), , drop = FALSE]
    if (anyNA(data)) {
        warning("Missing values detected; performing mean imputation.")
        for (j in seq_len(ncol(data))) {
            data[is.na(data[, j]), j] <- mean(data[, j], na.rm = TRUE)
        }
    }
    tmat <- T(data)
    n <- tmat[1, 1]
    U <- swp(tmat, 1)
    U <- if (scaled) 
        round(U/n, 3)
    else round(U, 3)
    varnames <- if (!is.null(colnames(data))) 
        colnames(data)
    else paste0("X", seq_len(ncol(data)))
    dimnames(U) <- list(c("(Intercept)", varnames), c("(Intercept)", 
        varnames))
    cat("\n", strrep("─", 60), "\n")
    cat(sprintf(" AUGMENTED PARAMETER MATRIX (%s)\n", ifelse(scaled, 
        "SCALED", "UNSCALED")))
    cat(strrep("─", 60), "\n\n")
    cat("Structure:\n")
    if (scaled) {
        cat(sprintf(" - Top-left:    -1/n       = % .5f\n", U[1, 
            1]))
        cat(" - First row/col: Mean vector\n")
        cat(" - Remaining:    Covariance matrix\n")
    }
    else {
        cat(sprintf(" - Top-left:    -n         = % .5f\n", U[1, 
            1]))
        cat(" - First row/col: Sum vector\n")
        cat(" - Remaining:    SSCP matrix\n")
    }
    cat("\n")
    result_df <- as.data.frame(U)
    rownames(result_df) <- rownames(U)
    if (interactive() || knitr::is_html_output()) {
        print(knitr::kable(result_df, caption = sprintf("AUGMENTED PARAMETER MATRIX (%s)", 
            ifelse(scaled, "SCALED", "UNSCALED"))) %>% kableExtra::kable_styling(bootstrap_options = c("striped", 
            "hover", "condensed"), full_width = FALSE))
    }
    else {
        print(result_df)
    }
    invisible(U)
}
