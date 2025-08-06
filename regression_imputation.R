regression_imputation <-
function (data, target = NULL, method = "lm", family = NULL, 
    return_imputed_only = FALSE, original_data = NULL) 
{
    if (is.matrix(data)) 
        data <- as.data.frame(data)
    if (ncol(data) < 2) 
        stop("Data must contain at least two columns for regression.")
    if (is.null(colnames(data))) 
        colnames(data) <- paste0("V", seq_len(ncol(data)))
    if (!is.null(original_data) && is.matrix(original_data)) 
        original_data <- as.data.frame(original_data)
    if (!is.null(original_data) && is.null(colnames(original_data))) 
        colnames(original_data) <- paste0("V", seq_len(ncol(original_data)))
    if (is.null(target)) {
        target_col <- colnames(data)[ncol(data)]
    }
    else if (is.numeric(target)) {
        if (target < 1 || target > ncol(data)) 
            stop("Target column index out of bounds.")
        target_col <- colnames(data)[target]
    }
    else if (is.character(target)) {
        if (!target %in% colnames(data)) 
            stop("Target column not found in data.")
        target_col <- target
    }
    else {
        stop("Invalid 'target' value.")
    }
    if (!any(is.na(data[[target_col]]))) {
        warning("No missing values found in the target column.")
        return(if (return_imputed_only) numeric(0) else data)
    }
    imputed_values <- rep(NA, sum(is.na(data[[target_col]])))
    missing_rows <- which(is.na(data[[target_col]]))
    valid_rows <- integer(0)
    for (i in seq_along(missing_rows)) {
        row_idx <- missing_rows[i]
        row_data <- data[row_idx, , drop = FALSE]
        predictors <- setdiff(colnames(data), target_col)
        available_predictors <- predictors[!is.na(row_data[predictors])]
        if (length(available_predictors) == 0) 
            next
        formula <- as.formula(paste(target_col, "~", paste(available_predictors, 
            collapse = " + ")))
        subset_complete <- complete.cases(data[, c(available_predictors, 
            target_col)])
        if (sum(subset_complete) < 2) 
            next
        model_data <- data[subset_complete, ]
        model <- switch(method, lm = lm(formula, data = model_data), 
            glm = {
                if (is.null(family)) stop("Specify 'family' for GLM.")
                glm(formula, data = model_data, family = family)
            }, stop("Unsupported method: use 'lm' or 'glm'"))
        prediction <- predict(model, newdata = row_data[, available_predictors, 
            drop = FALSE])
        imputed_values[i] <- prediction
        data[row_idx, target_col] <- prediction
        valid_rows <- c(valid_rows, row_idx)
    }
    if (return_imputed_only) {
        return(imputed_values)
    }
    else {
        return(data)
    }
}
