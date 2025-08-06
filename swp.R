swp <-
function(g, j) {
  # Input validation
  if (!is.matrix(g) || !is.numeric(g)) {
    stop("Input must be a numeric matrix")
  }
  if (nrow(g) != ncol(g)) {
    stop("Matrix must be square")
  }
  if (any(j < 1 | j > ncol(g))) {
    stop("Invalid pivot indices")
  }
  
  # Convert to matrix and preserve names
  g <- as.matrix(g)
  orig_names <- dimnames(g)
  
  for(i in j) {
    # Check for zero pivot
    if (abs(g[i,i]) < .Machine$double.eps) {
      stop(sprintf("Near-zero pivot (%.2e) at position %d", g[i,i], i))
    }
    
    pv <- 1/g[i,i]
    h <- g - g[,i] %*% t(g[i,])*pv  # Rank-1 update
    h[i,] <- g[i,]*pv
    h[,i] <- -g[,i]*pv
    h[i,i] <- pv
    g <- h
  }
  
  # Restore names
  dimnames(g) <- orig_names
  return(g)
}
