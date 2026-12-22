\name{att}
\alias{att}
\alias{plot.cem.att}
\alias{summary.cem.att}
\title{Example of ATT estimation from CEM output}
\description{
An example of ATT estimation from CEM output
}
\usage{
att(obj, formula, data, model="linear", extrapolate=FALSE, ntree=2000,
    multi=c("pairwise","baseline"), control.group=NULL)
\method{plot}{cem.att}(x, obj, data, vars=NULL, plot=TRUE, ecolors, ...)
\method{summary}{cem.att}(object, ...)
}
\arguments{
  \item{obj}{a \code{cem.match} or \code{cem.match.list} object}
  \item{formula}{a model formula. See Details.}
  \item{data}{a single data.frame or a list of data.frame's in case of \code{cem.match.list}}
  \item{model}{one model: \code{"linear"}, \code{"linear-RE"}, \code{"logit"}, \code{"rf"} or \code{"cox"}. See Details.}
  \item{extrapolate}{extrapolate the CEM restriced estimate to the whole data. Default = \code{FALSE}.}
  \item{ntree}{number of trees to generate in random forest model. Default = \code{2000}.}
  \item{multi}{for treatments with more than two categories: \code{"pairwise"}
   (the default) compares each level with the control level using the CEM
   weights of that comparison; \code{"baseline"} compares all levels with the
   baseline group of \code{cem} using the weights of \code{cem}. See Details.}
  \item{control.group}{for treatments with more than two categories and
   \code{multi="pairwise"}: the level of the treatment used as control.
   By default, the first level.}
  \item{x}{the output from the \code{att} function}
  \item{vars}{a vector of variable names to be used in the parallel plots. By default all variables
    involved in data matching are used.}
  \item{object}{an object of class \code{cem.att} function}
  \item{plot}{if \code{TRUE} the plot is produced, otherwise only calculations are made.}
  \item{ecolors}{a vector of three colors respectively for positive, zero and negative 
      treatment effect. Default \code{c("blue","black","red")}.}
  \item{...}{passed to the plot function or to \code{printCoefmat} for the method summary}
}
\details{

Argument \code{model} can be \code{lm, linear} for linear regression
model; \code{logit} for the the logistic model;
\code{lme, linear-RE} for the linear model with random effects. 
Also \code{rf, forest} for the randomforest algorithm, and
\code{cox, coxph} for the Cox proportional hazards model.

With \code{model = "cox"} the outcome is a survival time and the
\code{formula} has a \code{Surv} object on the left hand side, e.g.
\code{Surv(time, status) ~ T}. The model is estimated with
\code{\link[survival]{coxph}} on the matched units, using the CEM weights
and robust standard errors. In this case the quantity estimated is
\emph{not} the SATT but the hazard ratio of the treated versus the control
units: the output reports the hazard ratio with its confidence interval,
and the element \code{att.model} contains the estimates on the log hazard
scale. Values of the hazard ratio below 1 indicate a lower hazard for the
treated units. The option \code{extrapolate} and the plot method are not
available for this model. The same estimate is obtained with
\code{coxph(Surv(time, status) ~ T, data = data[obj$w > 0, ], 
weights = obj$w[obj$w > 0], robust = TRUE)}, which can be used directly when
more control on the model is needed (strata, time-varying covariates, etc.).

If the outcome is \code{y} and the
treatment variable is \code{T}, then a \code{formula} like \code{y ~ T}
will produce the simplest estimate the ATT: with lm, it is just the
coefficient on \code{T}, which is the same as the difference in means,
weighted by CEM stratum size.  Users can add covariates to span any
remaining imbalance after the match, such as \code{y ~ T + age + sex},
to adjust for variables \code{age} and \code{sex}.

The treatment variable must define two groups. If it is not a numeric
variable with values 0 and 1 (e.g., a factor, a character, a logical
or a numeric variable with other values), it is recoded to 0/1 for the
estimation: the first group, in the order of the levels of
\code{as.factor}, is the control group and the second is the treated
group. A message reports the recoding. For \code{model = "logit"},
factor, character and logical outcomes are recoded to 0/1, the first
level being the failure. Non-numeric treatments with more than two
groups are handled as explained below.

\bold{Treatments with more than two groups.} The type of the treatment
variable in \code{data} tells how it is used.

If the treatment is a \emph{factor} (or a character or logical
variable), its levels are categories and each level is compared with a
control level. Two types of comparison are available through the
argument \code{multi}:
\itemize{
\item \code{multi="pairwise"} (the default): for each level \eqn{k}
  other than the control level, chosen with \code{control.group}, only the
  units of level \eqn{k} and the control units are used, in the strata
  that contain both. The units of level \eqn{k} have weight 1 and the
  control units are given the CEM weights of this comparison, so that the
  estimate is the effect of level \eqn{k} versus the control on the units
  that received level \eqn{k}, i.e. an ATT. Each comparison has its own
  matched units, reported in the output; a stratum does not need to
  contain units of all the groups to be used.
\item \code{multi="baseline"}: a single model is estimated with the
  weights returned by \code{cem}, which uses only the strata containing
  units of all groups and weights every group to reproduce the
  distribution of the \code{baseline.group} of \code{cem} across strata.
  Each level is compared with the baseline group and all the estimates
  refer to the population of the baseline group.
}
In both cases the output is a table with one row per comparison. Only
the linear, logistic and Cox models are implemented, without
extrapolation, and the treatment must enter the formula with its name,
e.g. \code{y ~ T + age}. The weights used are returned in the element
\code{weights} of the output.

If the treatment is \emph{numeric} with more than two values, it is used
as a dose with a linear effect: the estimate is the effect of a one-unit
increase of the treatment, obtained with the weights of \code{cem}, and
it is not a SATT. To compare the levels with a control level instead,
transform the variable with \code{factor} in the data passed to
\code{att}; there is no need to run \code{cem} again.

In the case of multiply imputed datasets, the model is applied to each
single matched data and the ATT and is the standard error estimated
using the standard formulas for combining results of multiply imputed
data.  

When \code{extrapolate} = \code{TRUE}, the estimate model is extrapolated
to the whole set of data.


There is a \code{print} method for the output of \code{att}. Specifying the
option \code{TRUE} in a \code{print} command gives complete output from the
estimated model when availalble.

}
\value{
  A matrix of estimates with their standard error, or a list in
  the case of \code{cem.match.list}.  For \code{plot.att} a list of strata 
  estimated treatment effect and group ("positive", "negative", "zero") and 
  individual treatment and effect and group. The individual treatment effect
  and group is given by the treatment effect of the strata. Similarly for
  the group ("positive", "negative", "zero"). Also, colors associated to
  estimated treatment effects are returned for easy subsequent plotting.
} 
\references{
Iacus, King, Porro (2011) \doi{10.1198/jasa.2011.tm09599}

Iacus, King, Porro (2012) \doi{10.1093/pan/mpr013}
	
Iacus, King, Porro (2019) \doi{10.1017/pan.2018.29}
}
\author{Stefano Iacus, Gary King, and Giuseppe Porro}

\examples{ 
data(LL)
# random forests are random procedures: set the seed to reproduce the results
set.seed(123)

# cem match: automatic bin choice
mat <- cem(treatment="treated",data=LL, drop="re78", keep.all=TRUE)
mat
mat$k2k

# ATT estimate
homo1 <- att(mat, re78~treated,  data=LL)
rand1 <- att(mat, re78~treated,  data=LL, model="linear-RE")
rf1 <- att(mat, re78~treated,  data=LL, model="rf")

homo2 <- att(mat, re78~treated,  data=LL, extra=TRUE)
rand2 <- att(mat, re78~treated,  data=LL, model="linear-RE", extra=TRUE)
rf2 <- att(mat, re78~treated,  data=LL, model="rf", extra=TRUE)

homo1
summary(homo1)

rand1
rf1

homo2
rand2
rf2

plot( homo1, mat, LL, vars=c("age","education","re74","re75"))
plot( rand1, mat, LL, vars=c("age","education","re74","re75"))
plot( rf1, mat, LL, vars=c("age","education","re74","re75"))

plot( homo2, mat, LL, vars=c("age","education","re74","re75"))
plot( rand2, mat, LL, vars=c("age","education","re74","re75"))
plot( rf2, mat, LL, vars=c("age","education","re74","re75"))


# reduce the match into k2k using euclidean distance within cem strata
mat2 <- k2k(mat, LL, "euclidean", 1)
mat2
mat2$k2k

# ATT estimate after k2k
att(mat2, re78~treated, data=LL)

# Cox proportional hazards model for a survival outcome.
# LL has no survival times: we simulate them for illustration
set.seed(123)
LLs <- LL
n <- nrow(LLs)
event <- rexp(n, rate = 0.1*exp(-0.5*LLs$treated))
censor <- rexp(n, rate = 0.03)
LLs$time <- pmin(event, censor)
LLs$status <- as.numeric(event <= censor)

mat.s <- cem(treatment="treated", data=LLs, drop=c("re78","time","status"))
# the output reports a hazard ratio, not a SATT
att(mat.s, Surv(time, status) ~ treated, data=LLs, model="cox")

# Treatment with three levels: LL has a binary treatment, so we
# simulate one for illustration
set.seed(123)
LLm <- LL
LLm$program <- factor(sample(c("none","short","long"), nrow(LLm), replace=TRUE),
  levels=c("none","short","long"))
mat.m <- cem(treatment="program", data=LLm, drop=c("re78","treated"),
  baseline.group="none")
# each level versus the control level "none", with the CEM weights
# of each comparison (ATT of each level)
att(mat.m, re78 ~ program, data=LLm, control.group="none")
# all levels versus the baseline group of cem(), with the weights of cem()
att(mat.m, re78 ~ program, data=LLm, multi="baseline")

# example with missing data
# using multiply imputated data
# we use Amelia for multiple imputation
\donttest{

 if(require(Amelia)){
  data(LL)
  n <- dim(LL)[1]
  k <- dim(LL)[2]

# we generate missing values in 30 percent of the rows of LL data
# randomly in one colum per row
  set.seed(123)
  LL1 <- LL
  idx <- sample(1:n, .3*n)
  for(i in idx){
    LL1[i,sample(2:k,1)] <- NA
  }

  imputed <- amelia(LL1)
  imputed <- imputed$imputations[1:5]

  mat <- cem("treated", datalist=imputed, data=LL1, drop="re78")

  print(mat)
  
  att(mat, re78 ~ treated, data=imputed)
 }
}
}
\keyword{multivariate}

