\name{imbspace.shiny}
\alias{imbspace.shiny}
\alias{spacegraph.shiny}
\title{Interactive exploration of the space of matching solutions with shiny}
\description{
These functions open, in the browser, an interactive page to explore the
matching solutions stored in an object of class \code{imbalance.space} or
\code{spacegraph}. They are the \pkg{shiny} counterpart of the Tcl/Tk
windows opened by \code{\link{imbspace.plot}} and by the \code{plot} method
of \code{\link{spacegraph}}, and do not require Tcl/Tk.
}
\usage{
imbspace.shiny(obj, data, group="1", verbose=1)

spacegraph.shiny(obj, group="1",
    method.col=list(cem="#0000ff75", mdm="#ff000075", psm="#00ff0075",
                    matchit="#FF880075"),
    balance.metric="L1", N="treated", scale.var=TRUE,
    xlim=NULL, ylim=NULL, main=NULL, xlab=NULL, ylab=NULL, verbose=1)
}
\arguments{
  \item{obj}{an object of class \code{imbalance.space}, as returned by
  \code{\link{imbspace}}, or of class \code{spacegraph}, as returned by
  \code{\link{spacegraph}}.}
  \item{data}{the original data.}
  \item{group}{the group for which the number of matched units is
  reported on the horizontal axis.}
  \item{method.col}{a named list with the colour of each matching method.}
  \item{balance.metric}{the measure of balance on the vertical axis:
  \code{"L1"}, \code{"mdiff"} (average standardized difference in means)
  or \code{"mdisc"} (average Mahalanobis discrepancy).}
  \item{N}{the units counted on the horizontal axis: \code{"treated"},
  \code{"control"} or \code{"all"}. Any other value means that
  \code{group} is used.}
  \item{scale.var}{if \code{TRUE} the horizontal axis is scaled as
  \code{1/sqrt(n)}, otherwise it is linear in the number of units.}
  \item{xlim}{limits of the horizontal axis, as numbers of units.}
  \item{ylim}{limits of the vertical axis.}
  \item{main, xlab, ylab}{title and labels of the axes.}
  \item{verbose}{integer, controls output.}
}
\details{
The page shows the plot of the solutions: the number of matched units on
the horizontal axis and the imbalance on the vertical axis. A click on a
point selects that solution: the selected solution is highlighted and the
solutions which have at least as many matched units and no larger
imbalance are circled and listed in a table.

The cutpoints of the selected CEM solution are shown in one field for
each variable. They can be edited, as any \R expression which returns a
numeric vector (e.g. \code{c(17, 30, 40, 55)} or \code{seq(0, 40000,
by=5000)}), and a new solution is obtained and added to the plot with the
button \dQuote{Run CEM with these coarsenings}. Further arguments of
\code{\link{cem}} can be given in the field \dQuote{Additional CEM args},
e.g. \code{k2k=TRUE}. For a \code{spacegraph} object the page also shows
the call which reproduces the selected solution: the call can be edited
and run, and its result is added to the plot.

The button \dQuote{Done} (or closing the page) ends the session and
returns the selected solution.

The fields are evaluated as \R code in the current \R session, as it
happens in the Tcl/Tk windows.

The functions require the \pkg{shiny} package. When \R is not used
interactively only the plot of the solutions is produced.
}
\value{
An object of class \code{selected.cem}: a list with the cutpoints of the
selected solution (\code{breaks}), the number of matched units (\code{n}),
the value of the imbalance (\code{ML1}) and the cutpoints used to measure
the imbalance (\code{medianCP}). For a \code{spacegraph} object the list
also contains the matching method (\code{method}), the call of the
solution (\code{call}) and the \code{balance.metric}. \code{NULL} is
returned, invisibly, when \R is not interactive.
}
\references{
Iacus, King, Porro (2011) \doi{10.1198/jasa.2011.tm09599}

Iacus, King, Porro (2012) \doi{10.1093/pan/mpr013}

Iacus, King, Porro (2019) \doi{10.1017/pan.2018.29}
}
\author{Stefano Iacus, Gary King, and Giuseppe Porro}
\seealso{ \code{\link{imbspace}}, \code{\link{imbspace.plot}},
\code{\link{spacegraph}} }
\examples{
\donttest{
data(LL)
set.seed(123)
mat <- cem("treated", LL, drop="re78",
 cutpoints=list(age=4, education=4, re74=3, re75=3))

imb.raw <- L1.profile(LL$treated, LL[, mat$vars], M=50, plot=FALSE)

imbsp <- imbspace(mat, LL, depth=1, raw.profile=imb.raw, plot=FALSE,
 fixed=c("hispanic", "black", "married", "nodegree", "u74", "u75"))

if(interactive() && requireNamespace("shiny", quietly=TRUE)){
 sel <- imbspace.shiny(imbsp, data=LL)
 sel

 # the selected solution
 mat2 <- cem("treated", LL, drop="re78", cutpoints=sel$breaks)
 mat2
}

sp <- spacegraph("treated", LL, drop="re78", M=5,
                  R=list(cem=5, psm=5, mdm=5))

if(interactive() && requireNamespace("shiny", quietly=TRUE)){
 sel <- spacegraph.shiny(sp)
 sel$call
}
}
}
\keyword{hplot}
