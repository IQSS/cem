

print.cem.att <- function(x,full=FALSE,...){
 if(!is.null(x$tab)){
  cat("\n")
  print(x$tab)
  }


  if(!is.null(x$att.model)){    
   if(x$extrapolate)
    cat(sprintf("\n%s with extrapolation:\n\n",x$mod.type))
   else
    cat(sprintf("\n%s on CEM matched data:\n\n",x$mod.type))

   if(!is.null(x$multi)){
    if(x$multi=="pairwise")
     cat(sprintf("Each level of `%s' is compared with the control level `%s' using the CEM\nweights of that comparison: the estimate is the effect of the level on the\nunits that received it (ATT).\n\n", x$treatment, x$reference))
    else
     cat(sprintf("Each level of `%s' is compared with the baseline group `%s' using the weights\nof cem(): all the estimates refer to the population of the baseline group.\n\n", x$treatment, x$reference))
    if(identical(x$qoi, "hazard ratio")){
     cat("The estimates are hazard ratios, not SATT.\n\nHazard ratios:\n")
     print(t(x$hazard.ratio))
     cat("\nLog hazard ratios:\n")
    }
    printCoefmat(t(x$att.model), has.Pvalue=TRUE)
    cat("\n")
    return(invisible(x))
   }
   if(isTRUE(x$dose) && x$treatment %in% colnames(x$att.model)){
    tmp <- x$att.model[,x$treatment]
    what <- if(identical(x$qoi, "hazard ratio")) "log hazard ratio" else "effect"
    cat(sprintf("`%s' is used as a numeric dose: the estimate is the %s of a one-unit\nincrease of the treatment, not a SATT.\n\n", x$treatment, what))
    if(identical(x$qoi, "hazard ratio")){
     hr <- x$hazard.ratio[,x$treatment]
     cat(sprintf("Hazard ratio per unit of treatment: %f (p.value=%f)\n95%% conf. interval: [%f, %f]\n", 
      hr["Hazard ratio"], tmp["p-value"], hr["lower .95"], hr["upper .95"]))
    }
    cat(sprintf("Estimate per unit of treatment: %f (p.value=%f)\n95%% conf. interval: [%f, %f]\n\n", 
     tmp["Estimate"], tmp["p-value"], tmp["Estimate"] + tmp["Std. Error"]*qnorm(0.025), 
     tmp["Estimate"] + tmp["Std. Error"]*qnorm(0.975)))
    return(invisible(x))
   }
   if(identical(x$qoi, "hazard ratio")){
    cat("The estimate is a hazard ratio, not a SATT: a value below 1 means a lower\nhazard (longer survival) for the treated units, a value above 1 a higher one.\n\n")
    if(full || !(x$treatment %in% colnames(x$att.model))){
     cat("Hazard ratios:\n")
     print(x$hazard.ratio)
     cat("\nLog hazard ratios:\n")
     print(x$att.model)
    } else {
     tmp <- x$att.model[,x$treatment]
     hr <- x$hazard.ratio[,x$treatment]
     cat(sprintf("Hazard ratio (treated vs control): %f (p.value=%f)\n95%% conf. interval: [%f, %f]\n", 
      hr["Hazard ratio"], tmp["p-value"], hr["lower .95"], hr["upper .95"]))
     cat(sprintf("Log hazard ratio: %f (robust std. error: %f)\n\n", tmp["Estimate"], tmp["Std. Error"]))
    }
    return(invisible(x))
   }
   if(full){
    print(x$att.model)
   } else {
    if(!(x$treatment %in% colnames(x$att.model))){
     # e.g. the treatment enters the formula as factor(treatment)
     print(x$att.model)
     return(invisible(x))
    }
    tmp <- x$att.model[,x$treatment]
    cat(sprintf("SATT point estimate: %f (p.value=%f)\n95%% conf. interval: [%f, %f]\n\n", 
     tmp["Estimate"], tmp["p-value"], tmp["Estimate"] + tmp["Std. Error"]*qnorm(0.025), 
	 tmp["Estimate"] + tmp["Std. Error"]*qnorm(0.975)))
   }
  }  
}



plot.cem.att <- function(x, obj, data, vars=NULL, plot=TRUE, ecolors,...){
 if(is.null(x$TE))
  stop("no stratum-level treatment effects to plot: they are not available for this model (e.g. the Cox model or a model estimated with extrapolation)", call. = FALSE)
    #require(lattice, quietly=TRUE)
 if(!is.null(x$TE)){
  s <-  x$att.model["Std. Error", obj$treatment]
#  q1 <- quantile(x$TE, 0.25)
#  q3 <- quantile(x$TE, 0.75)
  q1 <- -s
  q3 <- s
  if(missing(ecolors))
	 ecolors <- c("blue","black","red")
  level <- rep("zero", length(x$TE))
  cols <-  rep(ecolors[2], length(x$TE))
  level[which(x$TE <= q1)] <- "negative"
  level[which(x$TE >= q3)] <- "positive"
  cols[which(x$TE <= q1)] <- ecolors[1]
  cols[which(x$TE >= q3)] <- ecolors[3]
  ord <- order(x$TE)
   if(x$extrapolate)
    title <- sprintf("\n%s with extrapolation\n\n",x$mod.type)
   else
    title <- sprintf("\n%s on CEM matched data\n\n",x$mod.type)
   if(plot)
	 p1 <- dotplot(x$TE[ord], main=title,xlab="Treatment Effect",ylab="CEM Strata",col=cols[ord],scales=list(y=list(draw=FALSE)))
  }

  stID <- names(x$TE)
  use.vars <- obj$vars
  if(!is.null(vars))
   use.vars <- vars
  tmp <- NULL
  if( x$extrapolate ){
    for(st in stID){
     idx <- which(obj$strata == st)
     tmp <- rbind(tmp, sapply( use.vars, function(i) mean(as.numeric(data[idx,i]))))
    } 
    tmp <- as.data.frame(tmp)       
  } else {
    for(st in stID){
     idx <- which(obj$mstrata == st)
     tmp <- rbind(tmp, sapply( use.vars, function(i) mean(as.numeric(data[idx,i]))))
    }
    tmp <- as.data.frame(tmp)     
  }
  rownames(tmp) <- stID
  tmp$level <- factor(level,levels=c("negative","zero","positive"),ordered=TRUE)   
  p21 <- NULL
  p22 <- NULL
  p23 <- NULL
  n.low <- length(which(level=="negative"))
  n.zero <- length(which(level=="zero"))
  n.high <- length(which(level=="positive"))
  if(plot){
	if(n.low>0)
	  p21 <- parallelplot(~ tmp[use.vars], subset=level=="negative", tmp, main="negative",alpha=1.5/n.low, col="blue")
    if(n.zero>0)
      p22 <- parallelplot(~ tmp[use.vars], subset=level=="zero", tmp, main="zero",alpha=1.5/n.zero, col="black")
    if(n.high>0)
      p23 <- parallelplot(~ tmp[use.vars], subset=level=="positive",  tmp, main="positive",alpha=1.5/n.high, col="red")
    plot(p1, split=c(1,1,1,2))
    if(!is.null(p21))
      plot(p21, split=c(1,2,3,2), newpage=FALSE)
    if(!is.null(p22))
      plot(p22, split=c(2,2,3,2), newpage=FALSE)
	if(!is.null(p23))
      plot(p23, split=c(3,2,3,2), newpage=FALSE)
  }
  names(level) <- stID	
  match( obj$mstrata, stID ) -> idx
  tmp1 <- level[idx]
  names(tmp1) <- rownames(obj$X)	
  tmp2 <- x$TE[idx]
  names(tmp2) <- rownames(obj$X)	
  names(cols) <- stID
  tmp3 <- cols[idx]	
  names(tmp3) <- rownames(obj$X)		
  return(invisible(list(st.egroup=level, st.TE=x$TE, st.ecol=cols, 
						 ind.egroup=tmp1, ind.TE=tmp2, ind.ecol=tmp3)))	
}


############### THE LME STUFF ##############


`att` <-
function (obj, formula, data, model="linear", extrapolate=FALSE,ntree=2000,
 multi=c("pairwise","baseline"), control.group=NULL) 
{
 multi <- match.arg(multi)

 mod.type <- NULL
 mod <- NULL

 if((class(obj)[1] != "cem.match") && (class(obj)[1] != "cem.match.list"))
  stop("Argument `obj' must be a `cem.match' or `cem.match.list' object") 

 # nothing to estimate if the matching solution is empty
 no.match <- function(x) !is.null(x$matched) && !any(x$matched)
 if(class(obj)[1] == "cem.match"){
  if(no.match(obj))
   stop("the `cem.match' object contains no matched units: the ATT cannot be estimated", call. = FALSE)
 } else {
  if(any(sapply(obj[names(obj) != "unique"], no.match)))
   stop("the `cem.match.list' object contains solutions with no matched units: the ATT cannot be estimated", call. = FALSE)
 }

 mods <- c("linear", "lm", "lme", "linear-RE", "logit", "logistic", "rf", "forest", "cox", "coxph")
 if(!(model %in% mods))
  stop(sprintf("model `%s' not yet implemented",model))

 if(model %in% c("lm", "linear")){
  mod <- "lm"
  mod.type <- "Linear regression model"
 }

 if(model %in% c("lme", "linear-RE")){
  mod <- "lme"
  mod.type <- "Linear random effect model"
 }

 if(model %in% c("forest", "rf")){
  mod <- "randomForest"
  mod.type <- "Random forest model"
 }

 if(model %in% c("logit", "logistic")){
  mod <- "glm"
  mod.type <- "Logistic model"
 }

 if(model %in% c("cox", "coxph")){
  mod <- "coxph"
  mod.type <- "Cox proportional hazards model"
  if(extrapolate)
   stop("`extrapolate = TRUE' is not available for the Cox model", call. = FALSE)
 }
 
  random.cem <- NULL
  random.all <- NULL
  ranef.cem <- NULL
  ranef.all <- NULL
  reg.cem <- NULL
  reg.all <- NULL
  rf.cem <- NULL

  TE <- NULL
  #if(require(nlme))
   control= lmeControl(maxIter=1000,opt="optim")

  if(class(obj)[1] == "cem.match"){

  # tibbles, data.tables, etc. do not drop dimensions like data.frames
  data <- as.data.frame(data)

  if(!(obj$treatment %in% colnames(data)))
   stop(sprintf("treatment variable `%s' not found in `data'", obj$treatment), call. = FALSE)
  if(NROW(data) != obj$n)
   stop("`data' must be the same data set used in the call to cem()", call. = FALSE)

  # The estimation below needs a numeric 0/1 treatment: the counterfactual
  # is obtained by setting the treatment to 0 and the ATT is the coefficient
  # of the treatment variable. Factor, character, logical or numeric
  # treatments with values other than 0/1 are recoded accordingly.
  tr <- data[[obj$treatment]]
  if(obj$n.groups == 2){
   if(!(is.numeric(tr) && all(tr %in% c(0,1)))){
    data[[obj$treatment]] <- as.numeric(obj$groups == obj$g.names[2])
    message(sprintf("Treatment variable `%s' recoded for estimation: `%s' = 0 (control), `%s' = 1 (treated)",
     obj$treatment, obj$g.names[1], obj$g.names[2]))
   }
  }

  # logistic model: factor, character or logical outcomes are recoded to 0/1
  # as glm() does (first level = failure)
  if(mod=="glm"){
   response <- all.vars(formula)[attr(terms(formula),"response")]
   if(length(response)==1 && response %in% colnames(data)){
    y <- data[[response]]
    if(is.character(y)) y <- factor(y)
    if(is.factor(y)) data[[response]] <- as.numeric(y != levels(y)[1])
    if(is.logical(y)) data[[response]] <- as.numeric(y)
   }
  }

  # Treatments with more than two groups. The type of the variable in
  # `data' tells how the treatment is used: a factor (or a character or
  # logical variable) is a set of categories, each compared with a
  # control level; a numeric variable is a dose with a linear effect.
  dose <- FALSE
  if(obj$n.groups > 2){
   if(!is.numeric(tr))
    return(att.multilevel(obj, formula, data, mod, mod.type, multi, control.group, extrapolate))
   dose <- TRUE
   message(sprintf("Treatment variable `%s' is numeric with %d values: it is used as a dose with a linear effect. Transform it with factor() to compare each level with a control level.",
    obj$treatment, obj$n.groups))
   if(mod %in% c("lm", "glm")){
    if(extrapolate)
     stop("`extrapolate = TRUE' is not available for treatments with more than two groups", call. = FALSE)
    att.model <- t(att.fit(mod, formula, data, obj$w))
    out <- list(att.model = att.model, tab=obj$tab, treatment=obj$treatment, extrapolate=extrapolate,
     mod.type=mod.type, TE=NULL, dose=TRUE)
    class(out) <- "cem.att"
    return(out)
   }
  }

  # Cox proportional hazards model for survival outcomes, e.g.
  # Surv(time, status) ~ treatment. The model is estimated on the matched
  # units with the CEM weights and robust standard errors. The quantity
  # estimated is a hazard ratio, not a SATT.
  if(mod=="coxph"){
   keep <- which(obj$w > 0)
   cdata <- data[keep, , drop=FALSE]
   cdata$.cem.weights <- obj$w[keep]
   out <- do.call(coxph, list(formula=surv.formula(formula), data=cdata, weights=as.name(".cem.weights"), robust=TRUE))
   cf <- summary(out)$coefficients
   se.col <- if("robust se" %in% colnames(cf)) "robust se" else "se(coef)"
   att.model <- rbind(cf[, "coef"], cf[, se.col], cf[, "z"], cf[, "Pr(>|z|)"])
   dimnames(att.model) <- list(c("Estimate", "Std. Error", "t value", "p-value"), rownames(cf))

   out <- list(att.model = att.model, tab=obj$tab, treatment=obj$treatment, extrapolate=extrapolate,
    mod.type=mod.type, TE=NULL, qoi="hazard ratio", hazard.ratio=hazard.ratio(att.model), dose=dose)
   class(out) <- "cem.att"
   return(out)
  }

  if(mod=="randomForest"){
      #requireNamespace("randomForest", quietly=TRUE)
   out <- do.call(mod, list(formula=formula, data=data, subset= obj$matched==TRUE & obj$groups==obj$g.names[1],ntree=ntree))
   response <- all.vars(formula)[attr(terms(formula),"response")]
   tmp.data <- data
   tmp.data[,obj$treatment] <- 0
   prd <- predict(out, tmp.data)
   TEi <- data[,response]-prd

   if(extrapolate){
    g <- function(i){
     idt <- which(obj$strata == i & obj$groups==obj$g.names[2])
	 mean(TEi[idt])
     }
    strata <- na.omit(unique(obj$strata))
    TE <- sapply(strata, g)
    names(TE) <- strata
    ww <- table(obj$strata, obj$groups)[,2] # hard coded
    w.coef <- weighted.mean(TE, ww, na.rm=TRUE)
    idx <- which(is.na(TE))
    if(length(idx)>0)
     TE <- TE[-idx]   
    rf.cem <- matrix(NA, 4,1)

    v0 <- var(data[obj$groups==obj$g.names[2],response])
    v1 <- var(prd[obj$groups==obj$g.names[2]])
	
	} else {
     g <- function(i){
      idt <- which(obj$mstrata == i & obj$groups==obj$g.names[2])
	  mean(TEi[idt])
     }
    mstrata <- na.omit(unique(obj$mstrata))
    TE <- sapply(mstrata, g)
    names(TE) <- mstrata
    ww <- table(obj$mstrata, obj$groups)[,2] # hard coded
    w.coef <- weighted.mean(TE, ww, na.rm=TRUE)
    idx <- which(is.na(TE))
    if(length(idx)>0)
     TE <- TE[-idx]   
    rf.cem <- matrix(NA, 4,1)

    v0 <- var(data[obj$matched==TRUE & obj$groups==obj$g.names[2],response])
    v1 <- var(prd[obj$matched==TRUE & obj$groups==obj$g.names[2]])
	}

   
	dimnames(rf.cem) <-  list(c("Estimate", "Std. Error", "t value", "p-value"), obj$treatment)
   
	rf.cem["Estimate", ] <- w.coef
	rf.cem["Std. Error",] <-  sqrt(( v1+v0 ) * sum(ww^2)/sum(ww)^2)
    rf.cem["t value",] <-  rf.cem["Estimate",]/rf.cem["Std. Error",]
    rf.cem["p-value",] <-  2*pnorm(-abs(rf.cem["t value",]))
    att.model <- rf.cem


	out <- list(att.model = att.model, tab=obj$tab, treatment=obj$treatment, extrapolate=extrapolate, mod.type=mod.type, TE=TE)
    class(out) <- "cem.att"
    return(out)

   } 

# random effects models
  if(mod=="lme"){
      #require(nlme, quietly=TRUE)
   data1 <- data
   data1$allID <- factor(obj$strata)
   data1$cemID <- factor(obj$mstrata)
   data1$matched <- obj$matched
   matched <- obj$matched
   f1 <- formula(sprintf(" ~ %s | allID",obj$treatment))   
   f2 <- formula(sprintf(" ~ %s | cemID",obj$treatment))   

   if(extrapolate){     
  # all data
    rand.try <- try(lme(update(formula, ~ . -cemID -allID - matched), data=data1, 
	  random = f1, keep.data=FALSE, control=control), silent=TRUE)
    #  if(class(rand.try) == "try-error"){
    if(inherits(rand.try,"try-error")){
     cat("\nCannot estimate the random effects model for the complete data set\n")  
	} else { 
     rand.all <- rand.try
     random.all <- t(summary(rand.all)$tTable)	 
	 rand.cf <- coef(rand.all)
     ww <- table(obj$strata, obj$groups)[,2] # hard coded

     cf.idx <- match(rownames(rand.cf), names(ww))
     rownames(random.all) <- c("Estimate", "Std. Error", "DF", "t value", "p-value")
	 w.coef <- apply(rand.cf, 2, function(x) weighted.mean( x, w=ww[cf.idx]))
     random.all["Estimate", ] <- w.coef
	 random.all["Std. Error",] <-  random.all["Std. Error",]*sqrt(sum(ww^2)/sum(ww)^2)
     random.all["t value",] <-  random.all["Estimate",]/random.all["Std. Error",]
     random.all["p-value",] <-  2*pnorm(-abs(random.all["t value",]))
	 att.model <- random.all
	 TE <- rand.cf[,obj$treatment]
	 names(TE) <- rownames(rand.cf)
	}
   } else {
# CEM restricted
    rand.try <- try(lme(update(formula, ~ . -cemID -allID - matched), data=data1, random = f2, 
	 subset=matched==TRUE, keep.data=FALSE, control=control), silent=TRUE)
     #if(class(rand.try) == "try-error"){
     if(inherits(rand.try,"try-error")){
     cat("\nCannot estimate the random effects model for the CEM matched subsample\n")   
    } else {
    rand.cem <- rand.try
	random.cem <- t(summary(rand.cem)$tTable)
	rand.cf <- coef(rand.cem)
    ww <- table(obj$mstrata, obj$groups)[,2] # hard coded
    cf.idx <- match(rownames(rand.cf), names(ww))
    rownames(random.cem) <- c("Estimate", "Std. Error", "DF", "t value", "p-value")
	w.coef <- apply(rand.cf, 2, function(x) weighted.mean( x, w=ww[cf.idx]))
    random.cem["Estimate", ] <- w.coef
	random.cem["Std. Error",] <-  random.cem["Std. Error",]*sqrt(sum(ww^2)/sum(ww)^2)
    random.cem["t value",] <-  random.cem["Estimate",]/random.cem["Std. Error",]
    random.cem["p-value",] <-  2*pnorm(-abs(random.cem["t value",]))
    ranef.cem <- random.effects(rand.cem)
	att.model <- random.cem
	TE <- rand.cf[,obj$treatment]
	names(TE) <- rownames(rand.cf)
    }
   }

   out <- list(att.model = att.model, tab=obj$tab, treatment=obj$treatment, extrapolate=extrapolate, mod.type=mod.type, TE=TE)

   class(out) <- "cem.att"
   return(out)
  }

  if(mod=="lm"){
   out <- do.call(mod, list(formula=formula, data=data, weights=obj$w))
   fit <- fitted(out)
   response <- all.vars(formula)[attr(terms(formula),"response")]
   tmp.data <- data
   tmp.data[,obj$treatment] <- 0
   prd <- predict(out, tmp.data)
   TEi <- data[,response]-prd
   g <- function(i){
    idt <- which(obj$mstrata == i & obj$groups==obj$g.names[2])
	mean(TEi[idt])
   }
   
   mstrata <- na.omit(unique(obj$mstrata))
   TE <- sapply(mstrata, g)
   names(TE) <- mstrata
   idx <- which(is.na(TE))
   if(length(idx)>0)
    TE <- TE[-idx]   

   reg.cem <- t(summary(out)$coefficients)
   rownames(reg.cem) <-  c("Estimate", "Std. Error",  "t value", "p-value")
   att.model <- reg.cem


   if(extrapolate){
    idx2 <- which(!obj$matched & obj$groups==obj$g.names[2])
    f3 <- formula(sprintf(" ~  . -%s ",obj$treatment)) 
    f4 <- update(formula, f3)
	tmp.data <- data[idx2,]
	tmp.data[obj$treatment] <- 0
    y1 <- predict(out, newdata=tmp.data)
    response <- all.vars(f4)[attr(terms(formula),"response")]
    tmp <- t.test(y1, data[idx2, response])
    att4 <- diff(tmp$estimate)
    att4.serr <- abs(diff(tmp$estimate)/tmp$statistic)
    p <- obj$tab[2,2]/obj$tab[1,2]
    att4 <-  (1-p) * att4 + p * reg.cem["Estimate",obj$treatment]
    reg.all <- matrix(NA, 4,1)
    rownames(reg.all) <- rownames(reg.cem)
    colnames(reg.all) <- obj$treatment
    reg.all["Estimate",1] <- att4 
    reg.all["Std. Error",1] <- sqrt( p^2 * reg.cem["Std. Error", obj$treatment]^2 +
      (1-p)^2 * att4.serr^2  )
    reg.all["t value",1] <- att4/reg.all["Std. Error",1]
    reg.all["p-value",1] <- 2*pnorm(-abs(reg.all["t value",1]))
    reg.cem <- NULL
	att.model <- reg.all
    TE <- NULL

	
    fit <- fitted(out)
    tmp.data <- data
	tmp.data[obj$treatment] <- 0
    prd <- predict(out, tmp.data)
	TEi <- data[,response]-prd
	 
    g <- function(i){
     idt <- which(obj$strata == i & obj$groups==obj$g.names[2])
	 if(length(idt)>0)
	  return(mean(TEi[idt]))
	 return(NA)
	}
   
   strata <- na.omit(unique(obj$strata))
   TE <- sapply(strata, g)
   names(TE) <- strata
   idx <- which(is.na(TE))
   TE <- TE[-idx]

   } 
    
   out <- list(att.model = att.model, tab=obj$tab, treatment=obj$treatment, extrapolate=extrapolate, mod.type=mod.type, TE=TE)
#  out <- list(att.model = att.model, reg.cem = reg.cem, random.cem=random.cem, random.all=random.all, tab=obj$tab, 
#   ranef.cem=ranef.cem, ranef.all=ranef.all, cem.model = out, treatment=obj$treatment,
#   reg.all = reg.all,   extrapolate=extrapolate, mod.type=mod.type)
  class(out) <- "cem.att"
  return(out)
 }

  if(mod=="glm"){
   out <- quiet.glm(do.call(mod, list(formula=formula, data=data, weights=obj$w,family="binomial")))
   fit <- fitted(out)
   response <- all.vars(formula)[attr(terms(formula),"response")]
   tmp.data <- data
   tmp.data[,obj$treatment] <- 0
   prd <- predict(out, tmp.data,type="response")
   TEi <- data[,response]-prd
   g <- function(i){
    idt <- which(obj$mstrata == i & obj$groups==obj$g.names[2])
	mean(TEi[idt])
   }
   
   mstrata <- na.omit(unique(obj$mstrata))
   TE <- sapply(mstrata, g)
   names(TE) <- mstrata
   idx <- which(is.na(TE))
   if(length(idx)>0)
    TE <- TE[-idx]   

   reg.cem <- t(summary(out)$coefficients)
   rownames(reg.cem) <-  c("Estimate", "Std. Error",  "t value", "p-value")
   att.model <- reg.cem


   if(extrapolate){
    idx2 <- which(!obj$matched & obj$groups==obj$g.names[2])
    f3 <- formula(sprintf(" ~  . -%s ",obj$treatment)) 
    f4 <- update(formula, f3)
	tmp.data <- data[idx2,]
	tmp.data[obj$treatment] <- 0
    y1 <- predict(out, newdata=tmp.data,type="response")
    response <- all.vars(f4)[attr(terms(formula),"response")]
    tmp <- t.test(y1, data[idx2, response])
    att4 <- diff(tmp$estimate)
    att4.serr <- abs(diff(tmp$estimate)/tmp$statistic)
    p <- obj$tab[2,2]/obj$tab[1,2]
    att4 <-  (1-p) * att4 + p * reg.cem["Estimate",obj$treatment]
    reg.all <- matrix(NA, 4,1)
    rownames(reg.all) <- rownames(reg.cem)
    colnames(reg.all) <- obj$treatment
    reg.all["Estimate",1] <- att4 
    reg.all["Std. Error",1] <- sqrt( p^2 * reg.cem["Std. Error", obj$treatment]^2 +
      (1-p)^2 * att4.serr^2  )
    reg.all["t value",1] <- att4/reg.all["Std. Error",1]
    reg.all["p-value",1] <- 2*pnorm(-abs(reg.all["t value",1]))
    reg.cem <- NULL
	att.model <- reg.all
    TE <- NULL

	
    tmp.data <- data
	tmp.data[obj$treatment] <- 0
    prd <- predict(out, tmp.data,type="response")
	TEi <- data[,response]-prd
	 
    g <- function(i){
     idt <- which(obj$strata == i & obj$groups==obj$g.names[2])
	 if(length(idt)>0)
	  return(mean(TEi[idt]))
	 return(NA)
	}
   
   strata <- na.omit(unique(obj$strata))
   TE <- sapply(strata, g)
   names(TE) <- strata
   idx <- which(is.na(TE))
   TE <- TE[-idx]

   } 
    
   out <- list(att.model = att.model, tab=obj$tab, treatment=obj$treatment, extrapolate=extrapolate, mod.type=mod.type, TE=TE)
  class(out) <- "cem.att"
  return(out)
 }


 }
 if(class(data)[1] != "list")
  stop("Argument `data' must be a list of `data.frame's")

 n.cems <- length(obj) - 1

 if(length(data) != n.cems)
  stop("lengths of `cem.match.list' object and `data' do not match")
  
 est <- vector(n.cems, mode="list")
 for(i in 1:n.cems){ 
  out <- att(obj[[i]], formula=formula, data = data[[i]], model=model, extrapolate=extrapolate,
   ntree=ntree, multi=multi, control.group=control.group)
  est[[i]] <- out
 }

 ncoef <- NCOL(est[[1]])
 
 qoi <- numeric(ncoef)
 seq <- numeric(ncoef)

 for(i in 1:n.cems){
  att.m <- est[[i]]$att.model
  qoi <- qoi + att.m["Estimate",]
  seq <- seq + att.m["Std. Error",]^2
 }

 
 qoi <- qoi/n.cems
 seq <- seq/n.cems


 s2 <- numeric(ncoef)
 for(i in 1:n.cems){
  att.m <- est[[i]]$att.model
  s2 <- s2 + (att.m["Estimate",] - qoi)^2
 }
 s2 <- s2/(n.cems-1)

 S <- sqrt(seq + s2*(1+1/n.cems))

 TE <- vector(n.cems, mode="list")
 for(i in 1:n.cems)
  TE[[i]] <- est[[i]]$TE

 att.model <- rbind(qoi, S)
 att.model <- rbind(att.model, att.model[1,]/att.model[2,]) # t value
 att.model <- rbind(att.model, 2*pnorm(-abs(att.model[3,]))) # p-value
 if(colnames(att.model)[1] == "qoi")
  colnames(att.model)[1] <- obj[[1]]$treatment
 rownames(att.model) <-  c("Estimate", "Std. Error",  "t value", "p-value")
 
 out <- list(mult=est, att.model = att.model, treatment=obj[[1]]$treatment, extrapolate=extrapolate, mod.type=mod.type, TE=TE) 
 if(identical(est[[1]]$qoi, "hazard ratio")){
  out$qoi <- "hazard ratio"
  out$hazard.ratio <- hazard.ratio(att.model)
 }
 out$multi <- est[[1]]$multi
 out$reference <- est[[1]]$reference
 out$dose <- est[[1]]$dose
 if(!is.null(out$multi))
  colnames(out$att.model) <- colnames(est[[1]]$att.model)
 class(out) <- "cem.att"
 out
}

# glm() with the binomial family warns about "non-integer #successes"
# when the weights are not integers, as the CEM weights are. The
# estimates are those of the weighted likelihood, so the warning is
# replaced by a note, printed once per session.
quiet.glm <- function(expr){
 noted <- FALSE
 out <- withCallingHandlers(expr, warning = function(w){
  if(grepl("non-integer #successes", conditionMessage(w))){
   noted <<- TRUE
   invokeRestart("muffleWarning")
  }
 })
 if(noted && !isTRUE(getOption("cem.glm.note.shown"))){
  message("Note: the logistic model is estimated by weighted likelihood with the CEM weights, which are not integers. This is the intended use: the corresponding warning of glm() is not shown.")
  options(cem.glm.note.shown = TRUE)
 }
 out
}

# Fits one model on the units with positive weights and returns the
# table of coefficients with columns Estimate, Std. Error, t value, p-value
att.fit <- function(mod, formula, data, w){
 keep <- which(w > 0)
 d <- data[keep, , drop=FALSE]
 d$.cem.weights <- w[keep]
 if(mod=="lm")
  cf <- summary(do.call(lm, list(formula=formula, data=d, weights=as.name(".cem.weights"))))$coefficients
 if(mod=="glm")
  cf <- summary(quiet.glm(do.call(glm, list(formula=formula, data=d, weights=as.name(".cem.weights"), family="binomial"))))$coefficients
 if(mod=="coxph"){
  cf <- summary(do.call(coxph, list(formula=surv.formula(formula), data=d, weights=as.name(".cem.weights"), robust=TRUE)))$coefficients
  se.col <- if("robust se" %in% colnames(cf)) "robust se" else "se(coef)"
  cf <- cf[, c("coef", se.col, "z", "Pr(>|z|)"), drop=FALSE]
 }
 colnames(cf) <- c("Estimate", "Std. Error", "t value", "p-value")
 cf
}

# CEM weights for the comparison of group `k' with the control group
# `ctrl': only the units of the two groups are used and only the strata
# containing both. The units of group k have weight 1 and the control
# units are weighted to reproduce the distribution of group k across
# strata, so that the comparison estimates the ATT for group k.
pairwise.weights <- function(obj, k, ctrl){
 g <- as.character(obj$groups)
 s <- as.character(obj$strata)
 w <- numeric(length(g))
 ik <- which(g==k & !is.na(s))
 ic <- which(g==ctrl & !is.na(s))
 common <- intersect(s[ik], s[ic])
 ik <- ik[s[ik] %in% common]
 ic <- ic[s[ic] %in% common]
 if(length(ik)==0)
  return(w)
 nk <- table(s[ik])
 nc <- table(s[ic])
 w[ik] <- 1
 w[ic] <- as.numeric(nk[s[ic]]/nc[s[ic]]) * length(ic)/length(ik)
 w
}

# att for treatments with more than two categories
att.multilevel <- function(obj, formula, data, mod, mod.type, multi, control.group, extrapolate){
 tr <- obj$treatment
 if(!(mod %in% c("lm", "glm", "coxph")))
  stop("for treatments with more than two groups att() implements the linear, the logistic and the Cox models only", call. = FALSE)
 if(extrapolate)
  stop("`extrapolate = TRUE' is not available for treatments with more than two groups", call. = FALSE)
 if(!(tr %in% all.vars(formula[[length(formula)]])))
  stop(sprintf("the treatment variable `%s' must appear in the right hand side of the formula", tr), call. = FALSE)
 rows <- c("Estimate", "Std. Error", "t value", "p-value")

 if(multi=="pairwise"){
  # each level is compared with the control level using the CEM weights
  # of that comparison: ATT of the level for the units of that level
  ref <- if(is.null(control.group)) obj$g.names[1] else as.character(control.group)
  if(!(ref %in% obj$g.names))
   stop(sprintf("`control.group' must be one of the groups of the treatment: %s", paste(obj$g.names, collapse=", ")), call. = FALSE)
  lev <- setdiff(obj$g.names, ref)
  att.model <- matrix(NA, 4, length(lev), dimnames=list(rows, sprintf("%s vs %s", lev, ref)))
  tab <- matrix(0, 2, length(lev), dimnames=list(c("Matched level", "Matched control"), colnames(att.model)))
  weights <- vector(length(lev), mode="list")
  names(weights) <- lev
  for(j in seq_along(lev)){
   w <- pairwise.weights(obj, lev[j], ref)
   weights[[j]] <- w
   tab[1, j] <- sum(w > 0 & obj$groups == lev[j])
   tab[2, j] <- sum(w > 0 & obj$groups == ref)
   if(tab[1, j]==0){
    warning(sprintf("no stratum contains units of both `%s' and `%s': this comparison is not estimated", lev[j], ref), call. = FALSE)
    next
   }
   d <- data
   d[[tr]] <- as.numeric(obj$groups == lev[j])
   cf <- att.fit(mod, formula, d, w)
   if(!(tr %in% rownames(cf)))
    stop(sprintf("the treatment variable must enter the formula as `%s'", tr), call. = FALSE)
   att.model[, j] <- cf[tr, ]
  }
 } else {
  # a single model with the weights of cem(): all levels are compared
  # with the baseline group on the population of the baseline group
  ref <- obj$baseline.group
  if(!is.null(control.group) && !identical(as.character(control.group), ref))
   warning(sprintf("with multi = \"baseline\" the reference level is the baseline group of cem(), `%s': `control.group' is ignored", ref), call. = FALSE)
  lev <- setdiff(obj$g.names, ref)
  d <- data
  d[[tr]] <- factor(as.character(obj$groups), levels=c(ref, lev))
  cf <- att.fit(mod, formula, d, obj$w)
  cn <- paste(tr, lev, sep="")
  if(!all(cn %in% rownames(cf)))
   stop(sprintf("the treatment variable must enter the formula as `%s'", tr), call. = FALSE)
  att.model <- t(cf[cn, , drop=FALSE])
  dimnames(att.model) <- list(rows, sprintf("%s vs %s", lev, ref))
  tab <- obj$tab
  weights <- obj$w
 }

 out <- list(att.model = att.model, tab=tab, treatment=tr, extrapolate=FALSE, mod.type=mod.type,
  TE=NULL, multi=multi, reference=ref, weights=weights)
 if(mod=="coxph"){
  out$qoi <- "hazard ratio"
  out$hazard.ratio <- hazard.ratio(att.model)
 }
 class(out) <- "cem.att"
 out
}

# hazard ratios and 95% confidence intervals from a table of
# estimates on the log hazard scale
hazard.ratio <- function(att.model){
 est <- att.model["Estimate", ]
 se <- att.model["Std. Error", ]
 hr <- rbind(exp(est), exp(est + se*qnorm(0.025)), exp(est + se*qnorm(0.975)))
 dimnames(hr) <- list(c("Hazard ratio", "lower .95", "upper .95"), colnames(att.model))
 hr
}


summary.cem.att <- function(object, ...) {
	if(inherits(object,"cem.att")){
		cat("\nTreatment effect estimation for data:\n\n")
		print(object$tab)
		
		if(object$extrapolate)
		cat(sprintf("\n%s estimated on all data\n\nCoefficients:\n",object$mod.type))  
		else
		cat(sprintf("\n%s estimated on matched data only\n\nCoefficients:\n",object$mod.type))  
		mod <- t(object$att.model) 
		printCoefmat(mod,has.Pvalue=TRUE, ...)
		if(identical(object$qoi, "hazard ratio")){
			cat("\nThe estimates are log hazard ratios, not SATT. Hazard ratios:\n")
			print(t(object$hazard.ratio))
		}
	}
}


# Makes the functions of the survival package used inside a formula, like
# Surv() and strata(), visible to the formula even when the package is
# not attached. Versions of survival before 3.8-1 look for them only in
# the environment of the formula, and Surv(time, status) ~ treatment
# failed with "could not find function Surv" without library(survival).
# Functions with these names already visible to the formula are kept.
surv.formula <- function(formula){
 parent <- environment(formula)
 if(is.null(parent))
  parent <- globalenv()
 env <- new.env(parent=parent)
 for(f in c("Surv", "strata", "cluster", "frailty", "pspline", "ridge")){
  if(!exists(f, envir=parent, mode="function"))
   assign(f, getExportedValue("survival", f), envir=env)
 }
 environment(formula) <- env
 formula
}
