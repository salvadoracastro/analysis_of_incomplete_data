augmented_param_matrix <-
function(data, scaled = TRUE) {
  # Validate input type and convert to matrix
  if (!is.matrix(data) && !is.data.frame(data)) stop("Input must be a matrix or data frame")
  data <- as.matrix(data)
  
  # Remove rows with all missing values to prevent errors in imputation
  data <- data[rowSums(is.na(data)) < ncol(data), , drop = FALSE]
  
  # ----- Iterative Regression Imputation with Mean Fallback -----
  impute_missing_iterative <- function(X, max_iter = 10, tol = 1e-6) {
    X <- as.matrix(X)
    n <- nrow(X)
    p <- ncol(X)
    varnames <- if (!is.null(colnames(X))) colnames(X) else paste0("X", seq_len(p))
    
    # Create logical matrix indicating missing values
    missing_mat <- is.na(X)
    
    # Initialize imputation info vector: mark all as "none" initially
    imputation_info <- setNames(rep("none", p), varnames)
    
    # Initial simple imputation: replace missing values with column means
    for (j in seq_len(p)) {
      if (any(missing_mat[, j])) {
        mean_j <- mean(X[, j], na.rm = TRUE)
        X[missing_mat[, j], j] <- mean_j
        imputation_info[j] <- "iterative"  # mark variables with missing data as "iterative"
      }
    }
    
    # Iterative refinement: regress each variable with missing values on others
    for (iter in seq_len(max_iter)) {
      X_old <- X  # store previous iteration to check convergence
      
      for (j in seq_len(p)) {
        # Only regress and impute if there are missing values for this variable
        if (any(missing_mat[, j])) {
          obs_idx <- !missing_mat[, j]  # observed cases for variable j
          predictors <- X[obs_idx, -j, drop = FALSE]  # other variables as predictors
          response <- X[obs_idx, j]  # observed values to regress on predictors
          test_set <- X[missing_mat[, j], -j, drop = FALSE]  # predictor data where j is missing
          
          if (ncol(predictors) >= 1 && nrow(predictors) > 1) {
            # Fit linear model to predict missing values
            fit <- try(lm(response ~ ., data = as.data.frame(predictors)), silent = TRUE)
            if (!inherits(fit, "try-error")) {
              preds <- predict(fit, newdata = as.data.frame(test_set))
              X[missing_mat[, j], j] <- preds
            } else {
              # Fallback: if regression fails, use mean imputation
              mean_j <- mean(X[, j], na.rm = TRUE)
              X[missing_mat[, j], j] <- mean_j
            }
          } else {
            # Fallback: insufficient data for regression, use mean imputation
            mean_j <- mean(X[, j], na.rm = TRUE)
            X[missing_mat[, j], j] <- mean_j
          }
        }
      }
      
      # Compute max absolute change in matrix to check convergence
      max_change <- max(abs(X - X_old))
      if (max_change < tol) {
        message(sprintf("Converged after %d iterations (max change = %.6f)", iter, max_change))
        # Update info to include number of iterations on variables with missing data
        imputation_info[imputation_info == "iterative"] <- paste0("iterative (converged in ", iter, " iters)")
        break
      }
    }
    
    list(data = X, info = imputation_info)
  }
  
  # Debug print before imputation
  cat("print data before imputation for debugging:\n")
  print(data)
  
  # Perform iterative imputation on data with missing values
  imputed <- impute_missing_iterative(data)
  data <- imputed$data
  imputation_info <- imputed$info
  
  # Debug print after imputation
  cat("print data after imputation for debugging:\n")
  print(data)
  
  # ----- Calculate Sufficient Statistics Matrix -----
  # Constructs augmented matrix of sums and cross-products, including intercept
  sufficient_statistics_matrix <- function(A) {
    X <- data.matrix(A)
    ONE_X <- cbind(1, X)  # Add intercept column of ones
    stats_matrix <- t(ONE_X) %*% ONE_X  # Cross-product matrix
    return(stats_matrix)
  }
  
  # ----- SWEEP Operator -----
  # Performs SWEEP transformation on matrix 'g' over pivot indices 'j'
  swp <- function(g, j) {
    g <- as.matrix(g)
    orig_names <- dimnames(g)
    for (i in j) {
      if (abs(g[i, i]) < .Machine$double.eps) stop(sprintf("Near-zero pivot %.2e at %d", g[i, i], i))
      pv <- 1 / g[i, i]
      h <- g - g[, i, drop = FALSE] %*% g[i, , drop = FALSE] * pv
      h[i, -i] <- g[i, -i] * pv
      h[-i, i] <- -g[-i, i] * pv
      h[i, i] <- pv
      # Symmetrize to maintain numeric stability
      h <- (h + t(h)) / 2
      g <- h
    }
    dimnames(g) <- orig_names
    return(g)
  }
  
  # Compute augmented sums and cross-products matrix
  tmat <- sufficient_statistics_matrix(data)
  
  # Debug print before sweeping
  cat("tmat before sweeping for debugging:\n")
  print(tmat)
  
  # Extract sample size from top-left element (intercept-intercept)
  n <- tmat[1, 1]
  
  # Perform SWEEP transformation pivoting on intercept row/column
  U <- swp(tmat, 1)
  
  # Scale if requested (dividing sums of squares by n for covariance)
  U <- if (scaled) {U / n} else {U}
  
  # Assign meaningful row and column names
  varnames <- if (!is.null(colnames(data))) colnames(data) else paste0("X", seq_len(ncol(data)))
  dimnames(U) <- list(c("(Intercept)", varnames), c("(Intercept)", varnames))
  
  # ----- Output Summary -----
  cat("\n", strrep("─", 60), "\n")
  cat(sprintf(" AUGMENTED PARAMETER MATRIX (%s)\n", ifelse(scaled, "SCALED", "UNSCALED")))
  cat(strrep("─", 60), "\n\n")
  
  cat("Structure:\n")
  if (scaled) {
    cat(sprintf(" - Top-left:    -1/n       = % .5f\n", U[1, 1]))
    cat(" - First row/col: Mean vector\n")
    cat(" - Remaining:    Covariance matrix\n")
  } else {
    cat(sprintf(" - Top-left:    -n         = % .5f\n", U[1, 1]))
    cat(" - First row/col: Sum vector\n")
    cat(" - Remaining:    SSCP matrix\n")
  }
  
  # Print imputation summary info for each variable
  cat("\nImputation summary:\n")
  for (v in names(imputation_info)) {
    cat(sprintf(" - %s: %s\n", v, imputation_info[[v]]))
  }
  cat("\n")
  
  # Prepare output data frame for display
  result_df <- as.data.frame(U)
  rownames(result_df) <- rownames(U)
  
  # Nicely formatted print if in interactive or HTML environment
  if (interactive() || knitr::is_html_output()) {
    print(
      knitr::kable(result_df, caption = sprintf("AUGMENTED PARAMETER MATRIX (%s)", ifelse(scaled, "SCALED", "UNSCALED"))) %>%
        kableExtra::kable_styling(
          bootstrap_options = c("striped", "hover", "condensed"),
          full_width = FALSE
        )
    )
  } else {
    print(result_df)
  }
  
  # Return list with parameter matrix and imputed data matrix invisibly
  invisible(list(Theta = U, Imputed = data))
}
