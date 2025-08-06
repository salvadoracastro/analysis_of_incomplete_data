EM_algorithm <-
function (data, tol = 9.9999999999999995e-07, max_iter = 500, 
    verbose = TRUE, init_method = "mean") 
{
    if (!is.matrix(data)) 
        data <- as.matrix(data)
    n <- nrow(data)
    p <- ncol(data)
    all_na_rows <- apply(data, 1, function(x) all(is.na(x)))
    data <- data[!all_na_rows, , drop = FALSE]
    if (init_method == "mean") {
        X_imp <- apply(data, 2, function(x) {
            x[is.na(x)] <- mean(x, na.rm = TRUE)
            x
        })
        aug <- augmented_parameter_matrix(X_imp, scaled = TRUE)
        mu <- aug[1, -1]
        sigma <- aug[-1, -1]
    }
    else if (init_method == "random") {
        mu <- rnorm(p)
        sigma <- diag(p)
        X_imp <- apply(data, 2, function(x) {
            x[is.na(x)] <- rnorm(sum(is.na(x)), mean = 0, sd = 1)
            x
        })
    }
    else {
        stop("init_method must be either 'mean' or 'random'")
    }
    loglik_trace <- numeric(max_iter)
    converged <- FALSE
    for (iter in 1:max_iter) {
        for (i in 1:nrow(data)) {
            missing <- is.na(data[i, ])
            if (any(missing)) {
                obs <- !missing
                sigma_oo <- sigma[obs, obs, drop = FALSE]
                sigma_mo <- sigma[missing, obs, drop = FALSE]
                X_imp[i, missing] <- mu[missing] + sigma_mo %*% 
                  solve(sigma_oo) %*% (X_imp[i, obs] - mu[obs])
            }
        }
        aug <- augmented_parameter_matrix(X_imp, scaled = TRUE)
        mu_new <- aug[1, -1]
        sigma_new <- aug[-1, -1]
        mu_diff <- max(abs(mu_new - mu))
        sigma_diff <- max(abs(sigma_new - sigma))
        if (any(eigen(sigma_new, only.values = TRUE)$values <= 
            0)) {
            warning("Covariance matrix not positive-definite at iteration ", 
                iter)
        }
        if (verbose) {
            loglik_trace[iter] <- sum(mvtnorm::dmvnorm(X_imp, 
                mean = mu_new, sigma = sigma_new, log = TRUE))
            cat(sprintf("Iter %4d | μ_diff = %8.2e | Σ_diff = %8.2e | LogLik = %10.4f\n", 
                iter, mu_diff, sigma_diff, loglik_trace[iter]))
        }
        mu <- mu_new
        sigma <- sigma_new
        if (mu_diff < tol && sigma_diff < tol) {
            converged <- TRUE
            break
        }
    }
    structure(list(mu = mu, sigma = sigma, iterations = iter, 
        converged = converged, loglik = if (verbose) loglik_trace[1:iter] else NULL, 
        imputed_data = round(X_imp, 2)), class = "em_result")
}
