`reduce.var` <-
function(x, breaks){
	if(is.numeric(x) | is.integer(x)){
	 if(is.null(breaks)){
	  breaks <- "sturges"
	  }
	 if(is.character(breaks)){
       breaks <- match.arg(tolower(breaks), c("sturges", 
                "fd", "scott", "ss"))
            breaks <- switch(breaks, sturges = nclass.Sturges(x), 
                 fd = nclass.FD(x), 
				 scott = nclass.scott(x), 
				 ss = nclass.ss(x),
                stop("unknown 'breaks' algorithm"))
        }
	 if(length(breaks) > 0){
		if(length(breaks)==1){
			rg <- range(x, na.rm=TRUE)
			breaks <- seq(rg[1],rg[2], length = breaks)
		}
		breaks <- unique(breaks)
		if(length(breaks)>1)
	     x <- cut(x, breaks=breaks, include.lowest = TRUE, labels = FALSE)
		else 	
		 x <- as.numeric(x) 
	 }
	} else {
	  # character variables are treated as factors: as.numeric()
	  # of a character vector would return only NA's
	  if(is.character(x))
	   x <- factor(x)
	  x <- as.numeric(x) 
	}
	return(list(x=x, breaks=breaks)) 
}

# transforms the character variables of a data.frame into factors,
# so that they are handled as categorical variables everywhere
char2factor <- function(data){
 if(!is.data.frame(data))
  return(data)
 for(i in seq_len(NCOL(data))){
  if(is.character(data[[i]]))
   data[[i]] <- factor(data[[i]])
 }
 data
}

# removes the levels without observations from a factor treatment: an
# empty level is not a treatment group and would make it impossible to
# find strata with units from all groups. A message tells the user,
# unless `quiet' is TRUE
drop.unused.treatment <- function(data, treatment, quiet=FALSE){
 if(!is.data.frame(data) || is.null(treatment) || length(treatment) != 1)
  return(data)
 x <- data[[treatment]]
 if(!is.factor(x))
  return(data)
 unused <- setdiff(levels(x), as.character(unique(x[!is.na(x)])))
 if(length(unused) == 0)
  return(data)
 if(!quiet)
  message(sprintf("\nThe treatment variable `%s' has no observations for the level(s) %s: they are dropped and not considered as treatment groups.",
   treatment, paste(sQuote(unused), collapse=", ")))
 data[[treatment]] <- droplevels(x)
 data
}

# transforms the factor/character variables in `vars' to numeric
# for the calculation of distances: the values of the levels are
# used if they are numbers, the integer codes of the levels otherwise
factor2numeric <- function(data, vars, what="k2k"){
 idf <- which(sapply(vars, function(v) is.factor(data[[v]]) | is.character(data[[v]])))
 if(length(idf)>0){
  cat(sprintf("\nTransforming factor/character variable to numeric to calculate distance in %s matching...\n", what))
  for(v in vars[idf]){
   x <- factor(data[[v]])
   lv <- suppressWarnings(as.numeric(levels(x)))
   if(any(is.na(lv)))
    data[[v]] <- as.numeric(x)
   else
    data[[v]] <- lv[x]
  }
 }
 data
}

reduce.data <- function(data, breaks=NULL, collapse=FALSE){
  if (!is.data.frame(data))
        stop("Data must be a dataframe", call. = FALSE)
 vnames <- colnames(data)
 nv <- length(vnames)
 new.breaks <- vector(dim(data)[2], mode="list")
 names(new.breaks) <- vnames
 for (i in 1:nv){
   tmp <- reduce.var(data[[i]], breaks[[vnames[i]]] )
   new.breaks[[vnames[i]]] <- tmp$breaks
   data[[i]] <- tmp$x
  }
 if(collapse)
  return(list(data=collapse.data(data), breaks=new.breaks))
 
 return(list(data=data, breaks=new.breaks))
}

collapse.data <- function(data){
  apply(data,1, function(x) paste(x, collapse="\r"))	
}
