likelihood_plot <-
function (y, var.name = "X", FUN = NULL, title = NULL) 
{
    if (!requireNamespace("shape", quietly = TRUE)) {
        install.packages("shape")
    }
    library(shape)
    if (!is.numeric(y)) 
        stop("Input must be numeric")
    if (all(is.na(y))) 
        stop("All values are NA")
    y_clean <- y[!is.na(y)]
    mu <- mean(y_clean)
    var <- var(y_clean)
    sd <- sqrt(var)
    x <- seq(from = mu - 3.5 * sd, to = mu + 3.5 * sd, length.out = 1000)
    if (is.null(FUN)) {
        FUN <- function(x, mu, var) {
            (1/sqrt(2 * pi * var)) * exp(-(x - mu)^2/(2 * var))
        }
    }
    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par))
    par(mar = c(5, 4, 4, 2) + 0.10000000000000001, mgp = c(3, 
        1, 0), las = 1)
    plot(x, FUN(x, mu, var), axes = FALSE, type = "l", lwd = 2, 
        col = "darkblue", xlab = "", ylab = "", main = if (is.null(title)) {
            bquote(N(.(round(mu, 2)) ~ "," ~ .(round(sd, 2))))
        }
        else {
            title
        })
    box()
    key_x <- c(mu, mu - 2 * sd, mu + 2 * sd)
    key_y <- FUN(key_x, mu, var)
    axis(1, at = key_x, labels = format(key_x, digits = 3))
    mtext(var.name, side = 1, line = 2.5, cex = 1.2)
    axis(2, at = pretty(range(key_y)))
    mtext("Likelihood", side = 2, line = 3, las = 0, cex = 1.2)
    abline(v = key_x, lty = 2, col = "gray50")
    segments(x0 = key_x, y0 = 0, y1 = key_y, lty = 3, col = "gray50")
    points(key_x, key_y, pch = 21, bg = "red", cex = 1.5)
    text(x = key_x, y = key_y * 1.1000000000000001, labels = c(expression(mu), 
        expression(mu - 2 * sigma), expression(mu + 2 * sigma)), 
        cex = 1.2)
}
