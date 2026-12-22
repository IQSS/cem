k2k <- function(obj, data, method=NULL, mpower=2, verbose=0, ratio=1){
  if(is.null(obj$X))
    stop("please first run cem() with option keep.all=TRUE")
  if(length(ratio)!=1 || is.na(ratio) || ratio<1 || ratio!=round(ratio))
    stop("`ratio' must be a positive integer")
  if(is.null(obj$treatment))   # nothing to do without a treatment variable
    return(invisible(obj))
  if(obj$n.groups != 2)
    stop("k2k matching requires a treatment variable with two groups")

  n.obs <- dim(data)[1]
  if(!is.null(method))
    data <- factor2numeric(data, obj$vars, "k2k")

  # Units of the baseline group are matched to `ratio' units of the
  # other group. In the matrix of distances the rows are the units of
  # group g.names[1] and the columns those of group g.names[2].
  base <- obj$baseline.group
  if(is.null(base) || !(base %in% obj$g.names))
    base <- obj$g.names[2]
  base.rows <- (base == obj$g.names[1])

  keep <- NULL             # indexes of the units retained
  sets <- rep(NA, n.obs)   # matched set of each retained unit
  n.sets <- 0

  for(i in obj$mstrataID){
    idx <- which(obj$mstrata==i)
    tmp <- obj$groups[idx]
    tr <- idx[which(tmp==obj$g.names[1])]
    ct <- idx[which(tmp==obj$g.names[2])]
    n.tr <- length(tr)
    n.ct <- length(ct)
    n <- n.tr+n.ct

    # number of matched sets that can be formed in this stratum
    if(base.rows)
      m <- min(n.tr, floor(n.ct/ratio))
    else
      m <- min(n.ct, floor(n.tr/ratio))
    if(m < 1)
      next

    idx2 <- c(tr, ct)
    balanced <- (ratio==1 && n.tr==n.ct)
    # with ratio=1 and the same number of units in the two groups all
    # the units of the stratum are retained: when method=NULL no random
    # number is generated and the units are paired in their order
    if(balanced && is.null(method)){
      keep <- c(keep, ct, tr)
      sets[tr] <- n.sets + 1:m
      sets[ct] <- n.sets + 1:m
      n.sets <- n.sets + m
      next
    }

    mat <- matrix(as.numeric(NA), n, n)
    if(is.null(method)){
      mat <- matrix(runif(n*n), n, n)
    } else {
      tmp <- data[idx2, obj$vars]
      if(sum(is.na(tmp)<1)) {
        mat <- as.matrix(dist(data[idx2, obj$vars], method=method, p=mpower))
      }
    }
    mat1 <- matrix(mat[1:n.tr,-(1:n.tr)], n.tr, n.ct)
    if(balanced && all(is.na(mat1)))  # no distance available: pair in order
      mat1[cbind(1:m, 1:m)] <- 0

    # greedy nearest neighbor matching: at each step the closest
    # available pair is matched; each unit of the baseline group
    # receives `ratio' units of the other group
    row.set <- rep(NA, n.tr)   # matched set of the rows
    col.set <- rep(NA, n.ct)   # matched set of the columns
    n.mate <- numeric(if(base.rows) n.tr else n.ct)
    opened <- 0
    for(k in 1:(m*ratio)){
      if(all(is.na(mat1))) break
      idxMin <- which(mat1 == min(mat1, na.rm=TRUE), arr.ind = TRUE)
      col <- idxMin[1,"col"]
      row <- idxMin[1,"row"]
      b <- if(base.rows) row else col
      if(n.mate[b]==0){
        opened <- opened + 1
        n.sets <- n.sets + 1
        if(base.rows) row.set[row] <- n.sets else col.set[col] <- n.sets
        # once m sets are open, the other baseline units are excluded
        if(opened == m){
          if(base.rows) mat1[is.na(row.set), ] <- NA else mat1[, is.na(col.set)] <- NA
        }
      }
      n.mate[b] <- n.mate[b] + 1
      if(base.rows){
        col.set[col] <- row.set[row]
        mat1[, col] <- NA
        if(n.mate[b] == ratio) mat1[row, ] <- NA
      } else {
        row.set[row] <- col.set[col]
        mat1[row, ] <- NA
        if(n.mate[b] == ratio) mat1[, col] <- NA
      }
    }
    # only complete sets are retained
    full <- if(base.rows) row.set[which(n.mate == ratio)] else col.set[which(n.mate == ratio)]
    row.set[!(row.set %in% full)] <- NA
    col.set[!(col.set %in% full)] <- NA
    sets[tr] <- row.set
    sets[ct] <- col.set
    keep <- c(keep, ct[!is.na(col.set)], tr[!is.na(row.set)])
  }

  if(length(keep)>0){
    obj$matched[-keep] <- FALSE
    obj$mstrata[-keep] <- NA
  } else {
    obj$matched[] <- FALSE
    obj$mstrata[] <- NA
    if(length(obj$mstrataID)>0)
      warning(sprintf("k2k: no stratum contains enough units to form a 1:%d matched set, no units are retained", ratio), call. = FALSE)
  }
  obj$mstrataID <- unique(na.omit(obj$mstrata))
  obj$w <- numeric(n.obs)
  obj$w[keep] <- 1
  # matched sets renumbered from 1
  sets[!obj$matched] <- NA
  obj$k2k.sets <- match(sets, sort(unique(na.omit(sets))))
  obj$k2k <- TRUE
  obj$k2k.ratio <- ratio
  obj$tab <- cem.summary(obj=obj, verbose=verbose)
  invisible(obj)
}
