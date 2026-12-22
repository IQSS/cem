# Shiny version of the interactive exploration of the space of matching
# solutions. These functions are the counterpart of the Tcl/Tk windows
# opened by imbspace.plot() and spacegraph.plot(): the plot of the
# solutions and the fields used to modify a solution live in the same
# browser page.
#
# The code is organised in three layers:
#  1. space.state.*(): translate an `imbalance.space' or a `spacegraph'
#     object into a common description of the points of the plot, plus
#     the functions which run a new matching solution;
#  2. space.*() helpers: pure functions (no shiny involved) for the
#     geometry, the plot and the parsing of the user input;
#  3. space.app(): the shiny application built on the two layers above.


have.shiny <- function()
	suppressWarnings(requireNamespace("shiny", quietly=TRUE))


# ---------------------------------------------------------------------
# helpers which do not depend on shiny
# ---------------------------------------------------------------------

# position on the horizontal axis of a solution with n matched units
space.x <- function(n, scale.var=TRUE){
	if(scale.var) 1/sqrt(n) else n
}

# solutions which are at least as good as solution `i': no fewer matched
# units and no larger imbalance
space.better <- function(pts, i){
	if(length(i) != 1)
		return(integer(0))
	which(pts$n >= pts$n[i] & pts$y <= pts$y[i])
}

# limits of the two axes: those chosen by the user or the range of the
# solutions, including the ones added during the session
space.limits <- function(st, pts){
	x <- space.x(pts$n, st$scale.var)
	x <- x[is.finite(x)]
	xlim <- st$xlim
	if(is.null(xlim)){
		xlim <- range(x)
		if(!st$scale.var)
			xlim <- rev(xlim)
	}
	ylim <- st$ylim
	if(is.null(ylim)){
		y <- pts$y[is.finite(pts$y)]
		ylim <- if(st$zero.origin) c(0, max(y)) else range(y)
	}
	if(diff(xlim) == 0) xlim <- xlim + c(-1, 1)*max(abs(xlim[1])*0.05, 1e-8)
	if(diff(ylim) == 0) ylim <- ylim + c(-1, 1)*max(abs(ylim[1])*0.05, 1e-8)
	list(xlim=xlim, ylim=ylim)
}

# index of the solution closest to a click on the plot. `click' is the
# list sent by shiny: besides the coordinates it carries the mapping
# between data and pixels (`domain' and `range'), which is used to measure
# the distance on the screen. Returns integer(0) when no solution is
# within `tol' pixels (or within 5% of the plot when the mapping is not
# available).
space.nearest <- function(st, pts, click, tol=15){
	if(is.null(click) || is.null(click$x) || is.null(click$y))
		return(integer(0))
	x <- space.x(pts$n, st$scale.var)
	y <- pts$y
	dom <- click$domain
	rng <- click$range
	if(!is.null(dom) && !is.null(rng)){
		sx <- (rng$right - rng$left)/(dom$right - dom$left)
		sy <- (rng$bottom - rng$top)/(dom$bottom - dom$top)
	} else {
		lim <- space.limits(st, pts)
		sx <- 1/diff(lim$xlim)
		sy <- 1/diff(lim$ylim)
		tol <- 0.05
	}
	d <- sqrt(((x - click$x)*sx)^2 + ((y - click$y)*sy)^2)
	d[!is.finite(d)] <- Inf
	if(!length(d) || all(is.infinite(d)))
		return(integer(0))
	i <- which.min(d)
	if(d[i] > tol)
		return(integer(0))
	i
}

# text shown in the fields of the cutpoints
space.deparse <- function(x){
	if(is.null(x))
		return("NULL")
	if(is.numeric(x))
		x <- signif(x, 7)
	paste(deparse(x, width.cutoff=500), collapse="")
}

# cutpoints written by the user, one string for each variable. A field
# which cannot be evaluated keeps the cutpoints in `default' and is
# reported in `errors'
space.parse.breaks <- function(texts, default, env=parent.frame()){
	vars <- names(default)
	breaks <- default
	errors <- character(0)
	for(i in seq_along(vars)){
		txt <- texts[[i]]
		if(is.null(txt) || !nzchar(trimws(txt)))
			next
		val <- tryCatch(eval(parse(text=txt), envir=env), error=function(e) e)
		if(inherits(val, "error") || !(is.null(val) || is.numeric(val)) || any(is.na(val))){
			errors <- c(errors, vars[i])
			next
		}
		breaks[i] <- list(val)
	}
	list(breaks=breaks, errors=errors)
}

# additional arguments for cem() written as "k2k=TRUE, method='euclidean'"
space.parse.args <- function(text, env=parent.frame()){
	if(is.null(text) || !nzchar(trimws(text)))
		return(list())
	val <- eval(parse(text=sprintf("list(%s)", text)), envir=env)
	if(length(val) > 0 && (is.null(names(val)) || any(!nzchar(names(val)))))
		stop("the additional arguments must be named, e.g. k2k=TRUE")
	val
}

# cutpoints as R code, used to show the call of a new CEM solution
space.breaks.code <- function(breaks){
	breaks <- breaks[!vapply(breaks, is.null, logical(1))]
	sprintf("list(%s)", paste(sprintf("%s=%s", names(breaks),
		vapply(breaks, space.deparse, character(1))), collapse=", "))
}

# description of the selected solution
space.info <- function(st, pts, i){
	if(length(i) != 1)
		return("")
	what <- if(identical(pts$Relaxed[i], "<raw>")) "Raw data: total units" else "Matched units"
	meth <- ""
	if(st$show.method && !identical(pts$Relaxed[i], "<raw>"))
		meth <- sprintf("Method=%s, ", toupper(pts$Method[i]))
	sprintf("%s%s=%d, %s=%.3f", meth, what, as.integer(round(pts$n[i])), st$metric, pts$y[i])
}

# the solutions at least as good as the selected one, as a table
space.better.table <- function(st, pts, i, max.rows=15){
	idx <- setdiff(space.better(pts, i), i)
	idx <- idx[order(pts$y[idx], -pts$n[idx])]
	idx <- head(idx, max.rows)
	tab <- data.frame(Solution=idx, Matched=as.integer(round(pts$n[idx])), pts$y[idx])
	names(tab)[3] <- st$metric
	if(st$show.method)
		tab$Method <- pts$Method[idx]
	else
		tab$Relaxed <- pts$Relaxed[idx]
	tab
}

# what the function returns to the user: the selected solution
space.selected <- function(st, pts, coars, i){
	if(length(i) != 1)
		return(NULL)
	out <- list(breaks=coars[[i]], n=pts$n[i], ML1=pts$y[i], medianCP=st$medianCP)
	if(st$show.method){
		out$method <- pts$Method[i]
		out$call <- pts$Call[i]
		out$balance.metric <- st$balance.metric
	}
	class(out) <- "selected.cem"
	out
}

# the plot of the space of solutions
space.draw <- function(st, pts, sel=integer(0)){
	lim <- space.limits(st, pts)
	x <- space.x(pts$n, st$scale.var)
	y <- pts$y
	is.raw <- pts$Relaxed == "<raw>"
	is.start <- pts$Relaxed == "<start>"
	is.new <- pts$Relaxed == "<new>"
	plain <- !(is.raw | is.start)

	plot(x[plain], y[plain], xlab=st$xlab, ylab=st$ylab, pch=20, cex=1.2,
		col=pts$col[plain], xlim=lim$xlim, ylim=lim$ylim, main="",
		axes=FALSE)
	title(main=st$main, line=2.6)
	axis(2)
	x1 <- pretty(lim$xlim, 5)
	if(st$scale.var){
		x1 <- x1[x1 > 0]
		axis(1, x1, round(1/x1^2))
	} else
		axis(1, x1, x1)
	box()

	# solutions at least as good as the selected one
	bet <- setdiff(space.better(pts, sel), sel)
	if(length(bet) > 0)
		points(x[bet], y[bet], pch=1, cex=1.4, col="black")

	if(any(is.raw)){
		points(x[is.raw], y[is.raw], col=st$raw.col, pch=21, bg=st$raw.bg)
		text(x[is.raw], y[is.raw], "raw", col=st$raw.col, adj=-0.5, cex=0.8)
	}
	if(any(is.start)){
		points(x[is.start], y[is.start], col="green3", pch=20)
		text(x[is.start], y[is.start], "start", col="green3", adj=-0.5, cex=0.8)
	}
	if(any(is.new))
		points(x[is.new], y[is.new], col=pts$col[is.new], pch=18, cex=1.3)

	if(length(sel) == 1 && is.finite(x[sel])){
		points(x[sel], y[sel], pch=21, cex=2.1, lwd=2, col="black", bg="orange")
	}

	# legend above the plot region
	if(st$show.method){
		meth <- setdiff(unique(pts$Method), "raw")
		lab <- meth
		lcol <- vapply(meth, function(mm) pts$col[pts$Method == mm][1], character(1))
		lpch <- rep(20, length(meth))
	} else {
		lab <- "cem"
		lcol <- pts$col[plain & !is.new][1]
		lpch <- 20
	}
	if(any(is.new)){
		lab <- c(lab, "new")
		lcol <- c(lcol, if(st$show.method) "grey30" else pts$col[is.new][1])
		lpch <- c(lpch, 18)
	}
	lab <- c(lab, "selected", "at least as good")
	lcol <- c(lcol, "black", "black")
	lpch <- c(lpch, 21, 1)
	legend("top", legend=lab, col=lcol, pch=lpch,
		pt.bg=c(rep(NA, length(lab) - 2), "orange", NA), horiz=TRUE, bty="n",
		xpd=TRUE, inset=c(0, -0.075), cex=0.85, pt.cex=1.2)
	invisible(lim)
}


# ---------------------------------------------------------------------
# description of the space: `imbalance.space' objects
# ---------------------------------------------------------------------

space.state.imbspace <- function(obj, data, group="1", verbose=1){
	if(!inherits(obj, "imbalance.space"))
		stop("obj must be of class `imbalance.space'")
	if(missing(data) || is.null(data) || !is.data.frame(data))
		stop("`data' must be the data frame used in cem() and imbspace()")
	g <- sprintf("G%s", group)
	if(!(g %in% colnames(obj$space)))
		stop(sprintf("group `%s' not found: the groups are %s", group,
			paste(sQuote(obj$match$g.names), collapse=", ")))
	m <- obj$match
	if(nrow(data) != length(m$strata))
		stop(sprintf("`data' has %d rows but the matching solution was obtained on %d observations", nrow(data), length(m$strata)))
	data <- char2factor(data)

	sp <- obj$space
	n <- sp[[g]]
	id.raw <- which(sp$Relaxed == "<raw>")
	id.start <- which(sp$Relaxed == "<start>")

	pts <- data.frame(n=n, y=sp$ML1, Relaxed=sp$Relaxed, Method="cem",
		Call=NA_character_, col=rgb(0.2, 0.2, 0.8), stringsAsFactors=FALSE)
	pts$Method[id.raw] <- "raw"

	start <- if(length(id.start) > 0) id.start[1] else id.raw[1]
	st <- list(pts=pts, coars=obj$coars, start=start,
		template=obj$coars[[start]],
		scale.var=TRUE, zero.origin=FALSE, xlim=NULL, ylim=NULL,
		xlab="number matched, scaled as 1/sqrt(matched)",
		ylab="median of L1 profile",
		main=space.info(list(show.method=FALSE, metric="ML1"), pts, start),
		metric="ML1", balance.metric="L1", show.method=FALSE, has.call=FALSE,
		raw.col="red", raw.bg="red", new.col=list(cem="cyan3"),
		medianCP=obj$medianCP,
		title="CEM: imbalance space")

	env <- new.env(parent=environment())
	st$env <- env

	# runs cem() with the new cutpoints and measures the solution in
	# the same way as imbspace()
	st$run.cem <- function(breaks, other.args=""){
		extra <- space.parse.args(other.args, env)
		args <- list(treatment=m$treatment,
			data=data[, c(m$vars, m$treatment), drop=FALSE],
			cutpoints=breaks, eval.imbalance=FALSE,
			baseline.group=m$baseline.group)
		args[names(extra)] <- extra
		mat <- do.call(cem, args)
		if(verbose >= 1)
			cat("\n... running new cem...\n")
		y <- L1.meas(m$groups, data=data[, m$vars, drop=FALSE],
			breaks=obj$medianCP, weights=mat$w)$L1
		list(n=unname(mat$tab["Matched", g]), y=y, Method="cem",
			Call=NA_character_, breaks=breaks)
	}
	st
}


# ---------------------------------------------------------------------
# description of the space: `spacegraph' objects
# ---------------------------------------------------------------------

space.state.spacegraph <- function(obj, objname="obj", group="1",
	method.col=list(cem="#0000ff75", mdm="#ff000075", psm="#00ff0075",
	matchit="#FF880075"), balance.metric="L1", N="treated", scale.var=TRUE,
	xlim=NULL, ylim=NULL, main=NULL, xlab=NULL, ylab=NULL, verbose=1){

	if(!inherits(obj, "spacegraph"))
		stop("obj must be of class `spacegraph'")
	balance.metric <- match.arg(balance.metric, c("L1", "mdiff", "mdisc"))
	data <- obj$data
	m <- obj$match

	# solutions with missing values in the table are dropped, together
	# with their coarsenings
	sp <- obj$space
	ok <- complete.cases(sp)
	coars <- obj$coars
	if(length(coars) == nrow(sp))
		coars <- coars[ok]
	sp <- sp[ok, , drop=FALSE]

	# the number of units on the horizontal axis
	count <- function(tab){
		pick <- function(gg){
			if(is.null(names(tab)) || !(gg %in% names(tab)))
				stop(sprintf("group `%s' not found in the matching solution", gg))
			as.numeric(tab[[gg]])
		}
		switch(N,
			treated = pick("1"),
			control = pick("0"),
			all = pick("1") + pick("0"),
			pick(as.character(group)))
	}
	n <- count(structure(as.list(sp[paste0("G", m$g.names)]), names=m$g.names))

	y <- switch(balance.metric, L1=sp$ML1, mdiff=sp$Mdiff, mdisc=sp$Mdisc)
	if(is.null(y) || any(is.na(y)))
		stop(sprintf("missing values for the balance metric `%s'", balance.metric))
	metric <- switch(balance.metric, L1="ML1", mdiff="Mdiff", mdisc="Mdisc")

	id.raw <- which(sp$Relaxed == "<raw>")
	id.start <- which(sp$Relaxed == "<start>")

	# colours: one for each method, the same for the unknown ones
	method.col <- as.list(method.col)
	other <- setdiff(unique(sp$Method), c("raw", names(method.col)))
	for(mm in other)
		method.col[[mm]] <- "#CC00FF75"
	col <- rep("cyan", nrow(sp))
	for(mm in names(method.col))
		col[sp$Method == mm] <- method.col[[mm]]

	# the calls shown to the user refer to the name of the object
	Call <- gsub("obj$", paste0(objname, "$"), sp$Call, fixed=TRUE)

	pts <- data.frame(n=n, y=y, Relaxed=sp$Relaxed, Method=sp$Method,
		Call=Call, col=col, stringsAsFactors=FALSE)

	start <- if(length(id.start) > 0) id.start[1] else id.raw[1]
	if(is.na(start))
		start <- 1

	# cutpoints initially shown: those of the starting solution or of
	# the first CEM solution (the other methods have no cutpoints)
	is.cem <- which(sp$Method == "cem")
	template <- if(start %in% is.cem) coars[[start]] else
		if(length(is.cem) > 0) coars[[is.cem[1]]] else m$breaks

	if(!is.null(xlim))
		xlim <- space.x(xlim, scale.var)

	st <- list(pts=pts, coars=coars, start=start, template=template,
		scale.var=scale.var, zero.origin=TRUE, xlim=xlim, ylim=ylim,
		xlab=if(!is.null(xlab)) xlab else if(scale.var)
			"number matched, scaled as 1/sqrt(matched)" else "number matched",
		ylab=if(!is.null(ylab)) ylab else switch(balance.metric, L1="L1",
			mdiff="Average Difference in Means",
			mdisc="Average Mahalanobis Discrepancy"),
		metric=metric, balance.metric=balance.metric, show.method=TRUE,
		has.call=TRUE, raw.col="black", raw.bg="white", new.col=method.col,
		medianCP=obj$medianCP, title="CEM: space of matching solutions")
	st$main <- if(!is.null(main)) main else
		sprintf("Total units=%d", as.integer(round(n[id.raw[1]])))

	# the calls are evaluated where `obj', the object under its own name,
	# the data and the cutpoints of the L1 profile are visible
	env <- new.env(parent=environment())
	assign("obj", obj, envir=env)
	if(make.names(objname) == objname)
		assign(objname, obj, envir=env)
	assign("data", data, envir=env)
	assign("rawCP", obj$medianCP, envir=env)
	st$env <- env

	all.vars <- c(m$treatment, m$vars)

	# balance of a matching solution given as weights on the full data
	measure.w <- function(w){
		switch(balance.metric,
			L1 = L1.meas(m$groups, data=data[, m$vars, drop=FALSE],
				breaks=obj$medianCP, weights=w)$L1,
			mdiff = mdiff(caliperdat=data[, all.vars], alldat=data[, all.vars],
				mvars=m$vars, tvar=m$treatment, wt=w),
			mdisc = mdisc2(caliperdat=data[, all.vars], alldat=data[, all.vars],
				mvars=m$vars, tvar=m$treatment, wt=w))
	}
	# balance of a solution given as the data set of the matched units
	measure.dat <- function(mdat, tvar){
		w <- mdat[, "weights"]
		switch(balance.metric,
			L1 = L1.meas(mdat[[tvar]], data=mdat[, m$vars, drop=FALSE],
				breaks=obj$medianCP, weights=w)$L1,
			mdiff = mdiff(caliperdat=mdat[, c(tvar, m$vars)],
				alldat=data[, c(tvar, m$vars)], mvars=m$vars, tvar=tvar, wt=w),
			mdisc = mdisc2(caliperdat=mdat[, c(tvar, m$vars)],
				alldat=data[, c(tvar, m$vars)], mvars=m$vars, tvar=tvar, wt=w))
	}

	# turns the result of a matching function into a point of the plot
	st$as.point <- function(mat, call.text, breaks=NULL){
		filler <- lapply(m$vars, function(v) c(0, 0))
		names(filler) <- m$vars
		if(inherits(mat, "cem.match")){
			if(is.null(mat$tab))
				stop("the cem solution has no treatment variable")
			tab <- structure(as.list(mat$tab["Matched", ]),
				names=sub("^G", "", colnames(mat$tab)))
			return(list(n=count(tab), y=measure.w(mat$w), Method="cem",
				Call=call.text, breaks=if(is.null(breaks)) mat$breaks else breaks))
		}
		if(inherits(mat, "psm.match") || inherits(mat, "mdm.match")){
			tvar <- as.character(as.formula(mat$call[["formula"]]))[2]
			return(list(n=count(as.list(mat$N)),
				y=measure.dat(mat$match.dat, tvar),
				Method=if(inherits(mat, "psm.match")) "psm" else "mdm",
				Call=call.text, breaks=filler))
		}
		if(inherits(mat, "matchit")){
			tab <- list("1"=mat$nn["Matched", "Treated"], "0"=mat$nn["Matched", "Control"])
			return(list(n=count(tab), y=measure.w(mat$weights), Method="matchit",
				Call=call.text, breaks=filler))
		}
		stop("the call must return a matching solution obtained with cem(), psm(), mdm() or matchit()")
	}

	st$run.cem <- function(breaks, other.args=""){
		extra <- space.parse.args(other.args, env)
		args <- list(treatment=m$treatment,
			data=data[, c(m$vars, m$treatment), drop=FALSE],
			cutpoints=breaks, eval.imbalance=FALSE,
			baseline.group=m$baseline.group)
		args[names(extra)] <- extra
		if(verbose >= 1)
			cat("\n... running new cem...\n")
		mat <- do.call(cem, args)
		other.args <- if(is.null(other.args)) "" else trimws(other.args)
		call.text <- sprintf("cem(%s$match$treatment, data=%s$data[,c(%s$match$vars,%s$match$treatment)], cutpoints=%s, eval.imbalance=FALSE%s)",
			objname, objname, objname, objname, space.breaks.code(breaks),
			if(nzchar(other.args)) paste(",", other.args) else "")
		st$as.point(mat, call.text, breaks)
	}

	st$run.call <- function(call.text){
		if(is.null(call.text) || !nzchar(trimws(call.text)) || identical(trimws(call.text), "none"))
			stop("there is no call to run for this solution")
		if(verbose >= 1)
			cat("\n... running the call ...\n")
		mat <- eval(parse(text=call.text), envir=env)
		st$as.point(mat, call.text)
	}
	st
}


# ---------------------------------------------------------------------
# the shiny application
# ---------------------------------------------------------------------

space.app <- function(st){
	if(!have.shiny())
		stop("package `shiny' is required: install.packages(\"shiny\")")

	vars <- names(st$template)
	nv <- length(vars)
	br.id <- sprintf("br_%d", seq_len(nv))

	has.cutpoints <- function(coars, pts, i){
		length(i) == 1 && pts$Method[i] %in% c("cem", "raw") &&
			!is.null(coars[[i]]) && identical(names(coars[[i]]), vars) &&
			!all(vapply(coars[[i]], function(b) all(b == 0), logical(1)))
	}

	fields <- lapply(seq_len(nv), function(i)
		shiny::textInput(br.id[i], label=vars[i],
			value=space.deparse(st$template[[i]]), width="100%"))

	call.panel <- NULL
	if(st$has.call)
		call.panel <- shiny::wellPanel(
			shiny::textAreaInput("call", "Call of the selected solution",
				value=if(is.na(st$pts$Call[st$start])) "" else st$pts$Call[st$start],
				rows=4, width="100%"),
			shiny::actionButton("runcall", "Run this call"))

	ui <- shiny::fluidPage(
		shiny::tags$head(shiny::tags$title(st$title),
			shiny::tags$style(shiny::HTML(
			".cem-info{font-weight:bold;font-size:110%;margin:6px 0 10px 0;}
			 .cem-msg{color:#b30000;white-space:pre-wrap;margin-top:8px;}
			 .cem-fields .form-group{margin-bottom:6px;}
			 .cem-fields input{font-family:monospace;font-size:12px;}
			 #call{font-family:monospace;font-size:12px;}"))),
		shiny::h3(st$title),
		shiny::fluidRow(
			shiny::column(7,
				shiny::plotOutput("space", click="space_click", height="480px"),
				shiny::helpText("Click on a solution to select it. The selected solution is the orange point;",
					"the circled solutions have at least as many matched units and no larger imbalance."),
				shiny::div(class="cem-info", shiny::textOutput("info")),
				shiny::h5("Solutions at least as good as the selected one"),
				shiny::tableOutput("better")),
			shiny::column(5,
				shiny::actionButton("done", "Done: return the selected solution",
					class="btn-primary", width="100%"),
				shiny::div(class="cem-msg", shiny::textOutput("msg")),
				shiny::tags$hr(),
				call.panel,
				shiny::wellPanel(class="cem-fields",
					shiny::h4("Cutpoints"),
					fields,
					shiny::textInput("cemargs", "Additional CEM args",
						value="", placeholder="e.g. k2k=TRUE", width="100%"),
					shiny::actionButton("runcem", "Run CEM with these coarsenings"))
			)
		)
	)

	server <- function(input, output, session){
		rv <- shiny::reactiveValues(pts=st$pts, coars=st$coars, sel=st$start,
			msg="", n.new=0L)

		current <- function()
			shiny::isolate(space.selected(st, rv$pts, rv$coars, rv$sel))

		# last cutpoints shown in the fields: used when a field is left
		# empty or cannot be evaluated
		shown <- function(){
			i <- shiny::isolate(rv$sel)
			if(has.cutpoints(shiny::isolate(rv$coars), shiny::isolate(rv$pts), i))
				shiny::isolate(rv$coars)[[i]]
			else
				st$template
		}

		# selecting a solution fills the fields with its cutpoints and call
		shiny::observeEvent(rv$sel, {
			i <- rv$sel
			if(has.cutpoints(rv$coars, rv$pts, i)){
				br <- rv$coars[[i]]
				for(k in seq_len(nv))
					shiny::updateTextInput(session, br.id[k], value=space.deparse(br[[k]]))
			}
			if(st$has.call){
				cl <- rv$pts$Call[i]
				shiny::updateTextAreaInput(session, "call", value=if(is.na(cl)) "" else cl)
			}
		})

		shiny::observeEvent(input$space_click, {
			i <- space.nearest(st, rv$pts, input$space_click)
			if(length(i) == 1){
				rv$sel <- i
				rv$msg <- ""
			}
		})

		output$space <- shiny::renderPlot(space.draw(st, rv$pts, rv$sel))
		output$info <- shiny::renderText(space.info(st, rv$pts, rv$sel))
		output$msg <- shiny::renderText(rv$msg)
		output$better <- shiny::renderTable(space.better.table(st, rv$pts, rv$sel),
			digits=3, striped=TRUE, spacing="xs")

		# runs a new solution, collecting errors and warnings, and adds
		# it to the plot
		add.solution <- function(expr.fun, note=NULL){
			warn <- character(0)
			res <- withCallingHandlers(
				tryCatch(expr.fun(), error=function(e) e),
				warning=function(w){
					warn <<- c(warn, conditionMessage(w))
					invokeRestart("muffleWarning")
				})
			msg <- c(note, unique(warn))
			if(inherits(res, "error")){
				rv$msg <- paste(c(sprintf("Error: %s", conditionMessage(res)), msg), collapse="\n")
				shiny::showNotification(conditionMessage(res), type="error", session=session)
				return(invisible(FALSE))
			}
			if(length(res$n) != 1 || is.na(res$n) || res$n <= 0 || is.na(res$y)){
				rv$msg <- paste(c("The new solution has no matched units: it is not added to the plot.", msg), collapse="\n")
				return(invisible(FALSE))
			}
			pts <- rv$pts
			k <- nrow(pts) + 1
			colr <- st$new.col[[res$Method]]
			if(is.null(colr))
				colr <- "cyan3"
			pts[k, ] <- list(res$n, res$y, "<new>", res$Method, res$Call, colr)
			coars <- rv$coars
			coars[k] <- list(res$breaks)
			rv$coars <- coars
			rv$pts <- pts
			rv$n.new <- rv$n.new + 1L
			rv$sel <- k
			rv$msg <- paste(msg, collapse="\n")
			invisible(TRUE)
		}

		shiny::observeEvent(input$runcem, {
			texts <- lapply(br.id, function(id) input[[id]])
			br <- space.parse.breaks(texts, shown(), st$env)
			note <- NULL
			if(length(br$errors) > 0)
				note <- sprintf("The cutpoints of %s cannot be evaluated: the previous ones have been used.",
					paste(sQuote(br$errors), collapse=", "))
			add.solution(function() st$run.cem(br$breaks, input$cemargs), note)
		})

		if(st$has.call)
			shiny::observeEvent(input$runcall, {
				add.solution(function() st$run.call(input$call))
			})

		finish <- function(){
			if(shiny::isRunning())
				shiny::stopApp(current())
		}
		shiny::observeEvent(input$done, finish())
		session$onSessionEnded(finish)
	}

	shiny::shinyApp(ui, server)
}

space.run <- function(st, launch.browser=getOption("shiny.launch.browser", interactive())){
	app <- space.app(st)
	res <- shiny::runApp(app, launch.browser=launch.browser, quiet=TRUE)
	if(inherits(res, "selected.cem"))
		return(res)
	invisible(NULL)
}


# ---------------------------------------------------------------------
# user functions
# ---------------------------------------------------------------------

imbspace.shiny <- function(obj, data, group="1", verbose=1){
	st <- space.state.imbspace(obj, data=data, group=group, verbose=verbose)
	if(!interactive()){
		space.draw(st, st$pts, st$start)
		return(invisible(NULL))
	}
	if(!have.shiny())
		stop("package `shiny' is required by imbspace.shiny(): install.packages(\"shiny\")")
	space.run(st)
}

spacegraph.shiny <- function(obj, group="1",
	method.col=list(cem="#0000ff75", mdm="#ff000075", psm="#00ff0075",
	matchit="#FF880075"), balance.metric="L1", N="treated", scale.var=TRUE,
	xlim=NULL, ylim=NULL, main=NULL, xlab=NULL, ylab=NULL, verbose=1){
	objname <- paste(deparse(substitute(obj)), collapse="")
	if(make.names(objname) != objname)
		objname <- "obj"
	st <- space.state.spacegraph(obj, objname=objname, group=group,
		method.col=method.col, balance.metric=balance.metric, N=N,
		scale.var=scale.var, xlim=xlim, ylim=ylim, main=main, xlab=xlab,
		ylab=ylab, verbose=verbose)
	if(!interactive()){
		space.draw(st, st$pts, st$start)
		return(invisible(NULL))
	}
	if(!have.shiny())
		stop("package `shiny' is required by spacegraph.shiny(): install.packages(\"shiny\")")
	space.run(st)
}
