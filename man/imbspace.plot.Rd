\name{imbspace.plot}
\alias{imbspace.plot}
\title{Plot of imbalance space diagnostic tool for CEM}
\description{
Plot of imbalance space diagnostic tool for CEM
}
\usage{
imbspace.plot(obj, group="1", data, explore=TRUE, verbose=1)
}
\arguments{
  \item{obj}{an object of class \code{imbalance.space}}
  \item{group}{character string denoting group id. Defaults to \code{"1"}.}
  \item{data}{data for running additional matching solutions.}
  \item{explore}{if \code{TRUE} the user can interact and find new solutions.}
  \item{verbose}{integer, controls output.}
}

\details{
In an interactive session, and with \code{explore=TRUE}, the solutions
are explored in a page opened in the browser, which requires the
\pkg{shiny} package. The page shows the plot of the solutions: the number
of matched units on the horizontal axis and the imbalance on the vertical
axis. A click on a point selects that solution: the selected solution is
highlighted, and the solutions which have at least as many matched units
and no larger imbalance are circled and listed in a table.

The cutpoints of the selected solution are shown in one field for each
variable. They can be edited, as any \R expression which returns a
numeric vector (e.g. \code{c(17, 30, 40, 55)} or \code{seq(0, 40000,
by=5000)}), and a new solution is obtained and added to the plot with the
button \dQuote{Run CEM with these coarsenings}. Further arguments of
\code{\link{cem}} can be given in the field \dQuote{Additional CEM args},
e.g. \code{k2k=TRUE}. The fields are evaluated as \R code in the current
\R session. The argument \code{data} is needed to run the new solutions.

The button \dQuote{Done} (or closing the page) ends the session and the
function returns the selected solution.

When \R is not interactive, when \code{explore=FALSE} or when
\pkg{shiny} is not installed, only the space of the solutions is plotted.

This plot shows the tradeoff in matching as a function of
imbalance and sample size.

The imbalance of the raw data is represented as a red plot and the initial
CEM solution as a green plot. All solutions below the green dot and left to
it are better than the user choice in terms of imbalance and number of
units matched.

} 
\value{
  \item{tab}{an object of class \code{selected.cem} with the cutpoints
  (\code{breaks}), the number of matched units and the imbalance of the
  selected solution; \code{NULL}, invisibly, when only the plot is
  produced.}
}
\references{
Iacus, King, Porro (2011) \doi{10.1198/jasa.2011.tm09599}

Iacus, King, Porro (2012) \doi{10.1093/pan/mpr013}
	
Iacus, King, Porro (2019) \doi{10.1017/pan.2018.29}
}
\author{Stefano Iacus, Gary King, and Giuseppe Porro}
\seealso{ \code{\link{imbspace}}, \code{\link{spacegraph}} }
\examples{
\donttest{
require(cem)

data(LL)
set.seed(123)
mat <- cem("treated", LL, drop=c("re78","treated"), 
 cut=list(age=4, edu=4, re74=3, re75=3), keep.all=TRUE)
mat

imb.raw <- L1.profile(LL$treated, LL[, mat$vars], M=250, plot=FALSE)

imbsp <- imbspace(mat, LL,depth=2, raw.profile=imb.raw, 
 maximal=6, minimal=2, fixed=c("hispanic", "black", "married", 
 "nodegree","u74","u75"), plot=FALSE)

tmp <- plot(imbsp,data=LL,explore=interactive())
tmp 
}
}
\keyword{datagen}

