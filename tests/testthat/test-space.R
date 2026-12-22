# the interactive exploration of the solutions: the logic is tested
# without a browser, the application through shiny::testServer()

make_imbspace <- function() {
  data(LL, package = "cem", envir = environment())
  set.seed(123)
  mat <- cem("treated", LL, drop = "re78",
             cutpoints = list(age = 4, education = 4, re74 = 3, re75 = 3))
  pr <- L1.profile(LL$treated, LL[, mat$vars], M = 20, plot = FALSE,
                   progress = FALSE)
  utils::capture.output(
    sp <- imbspace(mat, LL, depth = 1, raw.profile = pr, plot = FALSE,
                   verbose = 0,
                   fixed = c("black", "married", "nodegree", "hispanic",
                             "u74", "u75", "re74", "re75")))
  list(sp = sp, LL = LL, mat = mat)
}

test_that("imbspace() does not need keep.all=TRUE", {
  data(LL, package = "cem", envir = environment())
  set.seed(1)
  a <- cem("treated", LL, drop = "re78", keep.all = TRUE)
  b <- cem("treated", LL, drop = "re78")
  expect_null(b$X)
  pr <- L1.profile(LL$treated, LL[, a$vars], M = 10, plot = FALSE,
                   progress = FALSE)
  fx <- setdiff(a$vars, "age")
  utils::capture.output({
    sa <- imbspace(a, LL, raw.profile = pr, plot = FALSE, verbose = 0, fixed = fx)
    sb <- imbspace(b, LL, raw.profile = pr, plot = FALSE, verbose = 0, fixed = fx)
  })
  expect_equal(sa$space, sb$space)
  expect_equal(sa$coars, sb$coars)
  expect_error(imbspace(b, LL[1:50, ], plot = FALSE), "rows")
})

test_that("geometry and parsing helpers", {
  pts <- data.frame(n = c(100, 80, 120, 90), y = c(0.5, 0.4, 0.3, 0.6))
  expect_equal(space.better(pts, 1), c(1L, 3L))
  expect_equal(space.better(pts, 3), 3L)
  expect_equal(space.x(c(100, 25)), c(0.1, 0.2))
  expect_equal(space.x(c(100, 25), scale.var = FALSE), c(100, 25))

  st <- list(scale.var = TRUE, zero.origin = FALSE, xlim = NULL, ylim = NULL)
  expect_equal(space.nearest(st, pts, list(x = 0.1001, y = 0.501)), 1L)
  expect_length(space.nearest(st, pts, list(x = 0.095, y = 0.45)), 0)
  expect_length(space.nearest(st, pts, NULL), 0)
  # distances on the screen when the pixel mapping is available
  click <- list(x = 0.1, y = 0.49,
                domain = list(left = 0.09, right = 0.12, bottom = 0.3, top = 0.6),
                range = list(left = 0, right = 600, bottom = 400, top = 0))
  expect_equal(space.nearest(st, pts, click), 1L)
  click$y <- 0.45
  expect_length(space.nearest(st, pts, click), 0)

  def <- list(a = c(0, 1), b = c(0, 5, 10), c = 1:3, d = 2)
  br <- space.parse.breaks(list("c(0, 0.5, 1)", "", "nonsense(", "'x'"), def)
  expect_equal(br$breaks$a, c(0, 0.5, 1))
  expect_equal(br$breaks$b, def$b)
  expect_equal(br$breaks$c, def$c)
  expect_equal(br$errors, c("c", "d"))
  expect_equal(space.parse.args(""), list())
  expect_equal(space.parse.args("k2k=TRUE, k2k.ratio=2"), list(k2k = TRUE, k2k.ratio = 2))
  expect_error(space.parse.args("TRUE"), "named")
  expect_equal(eval(parse(text = space.deparse(c(1.5, 2, 1/3)))), c(1.5, 2, 1/3),
               tolerance = 1e-6)
})

test_that("imbalance space: new solutions are measured as in imbspace()", {
  o <- make_imbspace()
  st <- space.state.imbspace(o$sp, o$LL, verbose = 0)
  expect_equal(st$pts$Relaxed[st$start], "<start>")
  expect_equal(nrow(st$pts), length(st$coars))
  for (i in seq_len(nrow(st$pts))) {
    if (st$pts$Relaxed[i] == "<raw>") next
    r <- suppressMessages(st$run.cem(st$coars[[i]]))
    expect_equal(c(r$n, r$y), c(st$pts$n[i], st$pts$y[i]))
  }
  # the cutpoints as they are shown in the fields give the same solutions
  for (i in seq_len(nrow(st$pts))) {
    if (st$pts$Relaxed[i] == "<raw>") next
    br <- space.parse.breaks(lapply(st$coars[[i]], space.deparse), st$coars[[i]])
    expect_length(br$errors, 0)
    r <- suppressMessages(st$run.cem(br$breaks))
    expect_equal(c(r$n, r$y), c(st$pts$n[i], st$pts$y[i]))
  }
  x <- c(0.123456749, 5, 37431.6602)
  expect_lte(space.round(x)[1], x[1])
  expect_gte(space.round(x)[3], x[3])
  expect_equal(space.round(x), x, tolerance = 1e-6)
  expect_equal(space.round(c(0, 0.5, 1)), c(0, 0.5, 1))
  r <- st$run.cem(st$coars[[st$start]], "k2k=TRUE")
  expect_lte(r$n, st$pts$n[st$start])
  sel <- space.selected(st, st$pts, st$coars, st$start)
  expect_s3_class(sel, "selected.cem")
  expect_equal(sel$breaks, o$mat$breaks)
  expect_error(space.state.imbspace(o$sp, o$LL, group = "7"), "not found")
  expect_error(space.state.imbspace(o$sp, o$LL[1:10, ]), "rows")
  # the static plot
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_silent(space.draw(st, st$pts, st$start))
  # not interactive: only the plot
  expect_null(plot(o$sp, data = o$LL))
  expect_null(plot(o$sp))
  expect_null(plot(o$sp, group = "0", explore = FALSE))
  expect_error(plot(o$sp, group = "7"), "not found")
})

test_that("imbalance space: the shiny application", {
  skip_if_not_installed("shiny")
  o <- make_imbspace()
  st <- space.state.imbspace(o$sp, o$LL, verbose = 0)
  app <- space.app(st)
  expect_s3_class(app, "shiny.appobj")
  n0 <- nrow(st$pts)
  target <- which(st$pts$Relaxed == "age(5)")
  shiny::testServer(app, {
    expect_equal(rv$sel, st$start)
    # click on a solution
    session$setInputs(space_click = list(x = space.x(st$pts$n[target]),
                                         y = st$pts$y[target]))
    expect_equal(rv$sel, target)
    expect_match(output$info, sprintf("Matched units=%d", st$pts$n[target]))
    # click far from every solution: nothing changes
    session$setInputs(space_click = list(x = 5, y = 5))
    expect_equal(rv$sel, target)
    # new cutpoints for age, a wrong field for education
    session$setInputs(br_1 = "c(17, 30, 40, 55)", br_2 = "oops(", cemargs = "",
                      runcem = 1)
    expect_equal(nrow(rv$pts), n0 + 1)
    expect_equal(rv$sel, n0 + 1)
    expect_equal(rv$pts$Relaxed[n0 + 1], "<new>")
    expect_equal(rv$coars[[n0 + 1]]$age, c(17, 30, 40, 55))
    expect_equal(rv$coars[[n0 + 1]]$education, st$coars[[target]]$education)
    expect_match(rv$msg, "education")
    res <- current()
    expect_s3_class(res, "selected.cem")
    expect_equal(res$breaks$age, c(17, 30, 40, 55))
    # the same solution obtained directly
    m2 <- cem("treated", o$LL[, c(o$mat$vars, "treated")],
              cutpoints = res$breaks, eval.imbalance = FALSE)
    expect_equal(res$n, unname(m2$tab["Matched", "G1"]))
    # an error in the additional arguments is reported, nothing is added
    session$setInputs(cemargs = "nosucharg=1", runcem = 2)
    expect_equal(nrow(rv$pts), n0 + 1)
    expect_match(rv$msg, "Error")
  })
})

test_that("spacegraph: calls are rerun and added to the space", {
  skip_if_not_installed("shiny")
  skip_on_cran()
  data(LL, package = "cem", envir = environment())
  set.seed(123)
  utils::capture.output(
    sp <- spacegraph("treated", LL, drop = "re78", M = 5,
                     R = list(cem = 3, psm = 2, mdm = 2), verbose = 0,
                     progress = FALSE))
  for (bm in c("L1", "mdiff", "mdisc")) {
    st <- space.state.spacegraph(sp, objname = "sp", balance.metric = bm,
                                 verbose = 0)
    for (i in which(st$pts$Method != "raw")) {
      r <- suppressMessages(st$run.call(st$pts$Call[i]))
      expect_equal(c(r$n, r$y), c(st$pts$n[i], st$pts$y[i]), tolerance = 1e-6)
      expect_equal(r$Method, st$pts$Method[i])
    }
  }
  st <- space.state.spacegraph(sp, objname = "sp", N = "all", verbose = 0)
  expect_equal(st$pts$n, sp$space$G0 + sp$space$G1)
  expect_error(st$run.call("none"), "no call")
  expect_error(st$run.call("1 + 1"), "matching solution")

  # not interactive: only the plot, with the options of the user
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_null(plot(sp))
  expect_null(plot(sp, main = "Comparison", ylab = "L1", xlim = c(300, 50),
                   ylim = c(0, 0.7)))
  expect_null(plot(sp, N = "all", scale.var = FALSE))
  expect_null(plot(sp, balance.metric = "mdiff"))
  expect_null(plot(sp, balance.metric = "mdisc", explore = FALSE))
  expect_error(plot(sp, balance.metric = "nope"))
  st <- space.state.spacegraph(sp, objname = "sp", xlim = c(300, 50), verbose = 0)
  expect_equal(space.limits(st, st$pts)$xlim, 1/sqrt(c(300, 50)))

  st <- space.state.spacegraph(sp, objname = "sp", verbose = 0)
  n0 <- nrow(st$pts)
  icem <- which(st$pts$Method == "cem")[1]
  ipsm <- which(st$pts$Method == "psm")[1]
  shiny::testServer(space.app(st), {
    session$setInputs(space_click = list(x = space.x(st$pts$n[icem]),
                                         y = st$pts$y[icem]))
    expect_equal(rv$sel, icem)
    session$setInputs(cemargs = "", runcem = 1)
    expect_equal(c(rv$pts$n[n0 + 1], rv$pts$y[n0 + 1]),
                 c(st$pts$n[icem], st$pts$y[icem]))
    # the call of the new solution can be run again
    again <- st$run.call(rv$pts$Call[n0 + 1])
    expect_equal(again$n, st$pts$n[icem])
    session$setInputs(call = st$pts$Call[ipsm], runcall = 1)
    expect_equal(rv$pts$Method[n0 + 2], "psm")
    expect_equal(rv$pts$n[n0 + 2], st$pts$n[ipsm])
    session$setInputs(call = "stop('boom')", runcall = 2)
    expect_equal(nrow(rv$pts), n0 + 2)
    expect_match(rv$msg, "boom")
    expect_equal(current()$method, "psm")
  })
})
