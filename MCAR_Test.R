MCAR_Test <-
function (x, alpha = 0.050000000000000003, plot = TRUE, verbose = TRUE, 
    use_EM = FALSE, bartlett = TRUE, max_patterns = 10) 
{
    if (!is.matrix(x) && !is.data.frame(x)) 
        stop("Input must be a matrix or data frame")
    x_df <- as.data.frame(x)
    x_df[] <- lapply(x_df, function(col) if (is.numeric(col)) 
        col
    else as.numeric(as.factor(col)))
    x_df <- x_df[rowSums(!is.na(x_df)) > 0, , drop = FALSE]
    if (nrow(x_df) == 0) 
        stop("No non-missing rows found")
    na_patterns <- is.na(x_df)
    pattern_strings <- apply(na_patterns, 1, function(r) paste(which(r), 
        collapse = ","))
    pattern_counts <- table(pattern_strings)
    top_patterns <- head(sort(pattern_counts, decreasing = TRUE), 
        max_patterns)
    unique_patterns <- unique(na_patterns, MARGIN = 1)
    n_patterns <- nrow(unique_patterns)
    if (use_EM && requireNamespace("norm", quietly = TRUE)) {
        s <- norm::prelim.norm(as.matrix(x_df))
        ml_est <- norm::em.norm(s, showits = FALSE)
        grand_means <- norm::getparam.norm(s, ml_est)$mu
        grand_cov <- norm::getparam.norm(s, ml_est)$sigma
        estimation_method <- "EM-based ML"
    }
    else {
        grand_means <- colMeans(x_df, na.rm = TRUE)
        grand_cov <- cov(x_df, use = "pairwise.complete.obs")
        estimation_method <- "Pairwise-complete"
    }
    d2_total <- 0
    sum_k <- 0
    for (i in seq_len(n_patterns)) {
        pattern <- unique_patterns[i, ]
        pattern_data <- x_df[apply(na_patterns, 1, function(r) all(r == 
            pattern)), , drop = FALSE]
        observed_vars <- which(!pattern)
        n_j <- nrow(pattern_data)
        if (length(observed_vars) > 0 && n_j > 0) {
            pattern_means <- colMeans(pattern_data[, observed_vars, 
                drop = FALSE], na.rm = TRUE)
            pattern_cov <- grand_cov[observed_vars, observed_vars, 
                drop = FALSE]
            if (bartlett && n_j > 1) 
                pattern_cov <- ((n_j - 1)/n_j) * pattern_cov
            inv_cov <- tryCatch(solve(pattern_cov), error = function(e) MASS::ginv(pattern_cov))
            mean_diff <- pattern_means - grand_means[observed_vars]
            d2_total <- d2_total + n_j * t(mean_diff) %*% inv_cov %*% 
                mean_diff
            sum_k <- sum_k + length(observed_vars)
        }
    }
    df <- sum_k - ncol(x_df)
    p_value <- if (df > 0) 
        pchisq(d2_total, df, lower.tail = FALSE)
    else NA_real_
    decision <- ifelse(!is.na(p_value) && p_value < alpha, "Reject MCAR", 
        "Fail to reject MCAR")
    missing_summary <- list(total_missing = sum(is.na(x_df)), 
        pct_missing = mean(is.na(x_df)) * 100, worst_variable = names(which.max(colSums(is.na(x_df)))), 
        top_patterns = top_patterns, pattern_matrix = unique_patterns)
    result <- structure(list(statistic = as.numeric(d2_total), 
        df = df, p.value = p_value, alpha = alpha, decision = decision, 
        missing_patterns = n_patterns, estimation_method = estimation_method, 
        correction = ifelse(bartlett, "Bartlett", "None"), diagnostics = missing_summary, 
        data = x_df), class = "mcar_test")
    if (plot && df > 0) 
        .plot_mcar_test(result)
    if (verbose) 
        print(result)
    invisible(result)
}
.plot_mcar_test <-
function (obj) 
{
    old_par <- par(mar = c(5, 5, 4, 2) + 0.10000000000000001)
    on.exit(par(old_par))
    critical <- qchisq(1 - obj$alpha, obj$df)
    x_max <- max(critical, obj$statistic, qchisq(0.999, obj$df)) * 
        1.1000000000000001
    x_vals <- seq(0, x_max, length.out = 500)
    y_vals <- dchisq(x_vals, obj$df)
    y_max <- max(y_vals) * 1.3
    plot(x_vals, y_vals, type = "n", xlab = bquote(chi[.(obj$df)]^2), 
        ylab = "Density", main = bquote("Little's MCAR Test (" * 
            chi[.(obj$df)]^2 * " Distribution)"), cex.lab = 1.2, 
        cex.main = 1.3, ylim = c(0, y_max))
    lines(x_vals, y_vals, lwd = 2)
    x_accept <- seq(0, critical, length.out = 100)
    polygon(c(0, x_accept, critical), c(0, dchisq(x_accept, obj$df), 
        0), col = adjustcolor("lightgreen", alpha.f = 0.40000000000000002), 
        border = NA)
    x_reject <- seq(critical, x_max, length.out = 100)
    polygon(c(critical, x_reject, x_max), c(0, dchisq(x_reject, 
        obj$df), 0), col = adjustcolor("red", alpha.f = 0.40000000000000002), 
        border = NA)
    abline(v = critical, col = "red", lty = 2, lwd = 2)
    abline(v = obj$statistic, col = "blue", lwd = 2)
    text_y <- y_max * 0.65000000000000002
    text_x <- min(obj$statistic, x_max * 0.90000000000000002)
    text1 <- bquote(chi^2 == .(round(obj$statistic, 2)) ~ "," ~ 
        p == .(round(obj$p.value, 4)))
    text2 <- paste0("Critical value = ", round(critical, 3), 
        " (α=", obj$alpha, ")")
    text3 <- paste0("Decision: ", obj$decision)
    box_col <- ifelse(grepl("Reject", obj$decision), "lightpink", 
        "lightgreen")
    rect(text_x - strwidth(text2) * 0.59999999999999998, text_y - 
        0.050000000000000003 * y_max, text_x + strwidth(text2) * 
        0.59999999999999998, text_y + 0.070000000000000007 * 
        y_max, col = box_col, border = NA)
    text(text_x, text_y + 0.029999999999999999 * y_max, text1, 
        col = "darkred", cex = 1, font = 2)
    text(text_x, text_y, text2, col = "darkblue", cex = 0.90000000000000002, 
        font = 2)
    text(text_x, text_y - 0.029999999999999999 * y_max, text3, 
        col = "black", cex = 0.90000000000000002, font = 2)
    legend("topright", legend = c("Fail-to-reject", "Reject region", 
        "Test statistic", "Critical value"), fill = c(adjustcolor("lightgreen", 
        alpha.f = 0.40000000000000002), adjustcolor("red", alpha.f = 0.40000000000000002), 
        NA, NA), border = NA, col = c(NA, NA, "blue", "red"), 
        lty = c(NA, NA, 1, 2), lwd = c(NA, NA, 2, 2), bty = "n", 
        cex = 0.84999999999999998)
}
print.mcar_test <-
function (x, ...) 
{
    effect_size <- ifelse(x$df > 0, x$statistic/x$df, NA_real_)
    base_decision <- ifelse(grepl("Reject", x$decision), "Reject MCAR", 
        "Fail to reject MCAR")
    if (!is.na(effect_size)) {
        if (base_decision == "Reject MCAR" && effect_size >= 
            2) {
            decision_text <- "Strong evidence against MCAR (large effect)"
        }
        else if (base_decision == "Reject MCAR") {
            decision_text <- "Statistically significant deviation from MCAR"
        }
        else if (effect_size >= 2) {
            decision_text <- "Substantial effect despite non-significant p-value"
        }
        else if (effect_size >= 1.5) {
            decision_text <- "Moderate effect size - MCAR may not hold"
        }
        else {
            decision_text <- "No substantial evidence against MCAR"
        }
    }
    else {
        decision_text <- base_decision
    }
    cat("\nLittle's MCAR Test with Missing Pattern Analysis\n")
    cat(strrep("=", 69), "\n")
    cat(sprintf("%-25s %s\n", "Estimation method:", x$estimation_method))
    cat(sprintf("%-25s %s\n", "Small-sample correction:", x$correction))
    cat(strrep("-", 69), "\n")
    cat(sprintf("%-25s %.3f (df = %d)\n", "Test statistic:", 
        x$statistic, x$df))
    cat(sprintf("%-25s %.4f\n", "P-value:", x$p.value))
    cat(sprintf("%-25s %s\n", "Decision:", decision_text))
    cat(strrep("-", 69), "\n")
    if (!is.na(effect_size)) {
        cat(sprintf("%-25s %.3f\n", "Effect size (χ²/df):", 
            effect_size))
    }
    else {
        cat("- Effect size undefined (df = 0)\n")
    }
    cat(strrep("-", 69), "\n")
    cat("Missing Data Diagnostics:\n")
    cat(sprintf(" - Total missing values: %d (%.1f%%)\n", x$diagnostics$total_missing, 
        x$diagnostics$pct_missing))
    cat(sprintf(" - Variable with most NAs: %s (%d missing)\n", 
        x$diagnostics$worst_variable, sum(is.na(x$data[, x$diagnostics$worst_variable]))))
    cat("\nTop Missing Patterns:\n")
    for (i in seq_along(x$diagnostics$top_patterns)) {
        patt <- names(x$diagnostics$top_patterns)[i]
        vars <- if (patt == "") {
            "Complete cases"
        }
        else {
            colnames(x$data)[as.numeric(strsplit(patt, ",")[[1]])]
        }
        patt_desc <- if (length(vars) > 0) 
            paste(vars, collapse = ", ")
        else "Complete cases"
        cat(sprintf("%2d. %-20s (n = %d)\n", i, patt_desc, x$diagnostics$top_patterns[i]))
    }
    cat(strrep("=", 69), "\n")
}
