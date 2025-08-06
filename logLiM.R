logLiM <-
function (x, title = NULL) 
{
    require(graphics, quietly = TRUE)
    require(shape, quietly = TRUE)
    mu_hat <- mean(x, na.rm = TRUE)
    var_hat <- as.numeric(var(x, na.rm = TRUE))
    mu_seq <- seq(mu_hat - 6 * sqrt(var_hat), mu_hat + 6 * sqrt(var_hat), 
        by = 0.01)
    log_lik <- sapply(mu_seq, function(mu_i) {
        sum(dnorm(x, mean = mu_i, sd = sqrt(var_hat), log = TRUE))
    })
    plot(mu_seq, log_lik, type = "l", lwd = 4, col = "darkgreen", 
        xlab = "Mean", ylab = "Log-Likelihood", ylim = c(min(log_lik), 
            max(log_lik) + 0.20000000000000001 * diff(range(log_lik))), 
        main = ifelse(is.null(title), "Log-Likelihood of the Mean", 
            title))
    max_idx <- which.max(log_lik)
    max_mu <- mu_seq[max_idx]
    max_ll <- log_lik[max_idx]
    segments(x0 = max_mu, y0 = min(log_lik), x1 = max_mu, y1 = max_ll, 
        col = "black", lty = 2)
    segments(x0 = min(mu_seq), y0 = max_ll, x1 = max_mu, y1 = max_ll, 
        col = "black", lty = 2)
    Arrowhead(x0 = max_mu, y0 = min(log_lik), angle = 270, arr.lwd = 0.29999999999999999, 
        arr.length = 0.40000000000000002, arr.col = "black", 
        arr.type = "curved")
    points(max_mu, max_ll, pch = 21, bg = "darkgreen", col = "white", 
        cex = 0.90000000000000002)
    text(max_mu, max_ll, labels = round(max_mu, 4), pos = 3)
    invisible(data.frame(mu = mu_seq, logLik = log_lik))
}
