logLiV <-
function (x, title = NULL) 
{
    require(graphics, quietly = TRUE)
    require(shape, quietly = TRUE)
    mu_hat <- mean(x, na.rm = TRUE)
    var_hat <- as.numeric(var(x, na.rm = TRUE))
    var_seq <- seq(var_hat * 0.5, var_hat * 1.5, by = 0.10000000000000001)
    log_lik <- sapply(var_seq, function(v) {
        sum(dnorm(x, mean = mu_hat, sd = sqrt(v), log = TRUE))
    })
    plot(var_seq, log_lik, type = "l", lwd = 5, col = "darkgreen", 
        xlab = "Variance", ylab = "Log-Likelihood", ylim = c(min(log_lik), 
            max(log_lik) + 0.20000000000000001 * diff(range(log_lik))), 
        main = ifelse(is.null(title), "Log-Likelihood of the Variance", 
            title))
    max_idx <- which.max(log_lik)
    max_var <- var_seq[max_idx]
    max_ll <- log_lik[max_idx]
    segments(x0 = max_var, y0 = min(log_lik), x1 = max_var, y1 = max_ll, 
        col = "black", lty = 2)
    segments(x0 = min(var_seq), y0 = max_ll, x1 = max_var, y1 = max_ll, 
        col = "black", lty = 2)
    Arrowhead(x0 = max_var, y0 = min(log_lik), angle = 270, arr.lwd = 0.29999999999999999, 
        arr.length = 0.40000000000000002, arr.col = "black", 
        arr.type = "curved")
    points(max_var, max_ll, pch = 21, bg = "darkgreen", col = "white", 
        cex = 0.90000000000000002)
    text(max_var, max_ll, labels = round(max_var, 4), pos = 3)
    invisible(data.frame(variance = var_seq, logLik = log_lik))
}
