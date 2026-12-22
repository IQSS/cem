# runs an expression discarding what it prints and its messages
quiet <- function(expr){
  utils::capture.output(res <- suppressMessages(expr))
  res
}

# univariate L1 computed directly from the histograms of the two groups
manual_L1 <- function(x, g, breaks, w = rep(1, length(x))){
  b <- cut(x, breaks, include.lowest = TRUE)
  lev <- unique(g)
  f <- sapply(lev, function(l){
    i <- which(g == l)
    s <- tapply(w[i], b[i], sum)
    s[is.na(s)] <- 0
    s/sum(w[i])
  })
  sum(abs(f[, 1] - f[, 2]))/2
}
