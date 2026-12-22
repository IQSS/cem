plot.imbalance.space <- function(...) imbspace.plot(...)

print.selected.cem <- function(x, ...){
	print(x$breaks)
}

# Plot of the space of CEM solutions. In an interactive session, and
# with explore=TRUE, the solutions are explored in the browser through
# the shiny application defined in space.explore.R; otherwise only the
# plot is produced.
imbspace.plot <- function(obj, group="1", data, explore=TRUE, verbose=1){
	if(!inherits(obj, "imbalance.space"))
		stop("obj must be of class `imbalance.space'")
	if(missing(data))
		data <- NULL
	explore <- isTRUE(explore) && interactive()
	if(explore && is.null(data)){
		message("\nThe data are needed to explore the solutions interactively, e.g. plot(obj, data=mydata): only the plot is produced.")
		explore <- FALSE
	}
	if(explore && !have.shiny()){
		message("\nThe interactive exploration of the solutions requires the package `shiny' (install.packages(\"shiny\")): only the plot is produced.")
		explore <- FALSE
	}
	st <- space.state.imbspace(obj, data=data, group=group, verbose=verbose)
	if(!explore){
		space.draw(st, st$pts)
		return(invisible(NULL))
	}
	space.run(st)
}
