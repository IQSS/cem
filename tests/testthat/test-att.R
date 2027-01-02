data(LL)

test_that("att with the linear model is the weighted regression", {
  m <- quiet(cem("treated", LL, drop = "re78"))
  est <- quiet(att(m, re78 ~ treated, data = LL))
  ref <- coef(summary(lm(re78 ~ treated, data = LL, weights = m$w)))
  expect_equal(unname(est$att.model["Estimate", "treated"]), unname(ref["treated", "Estimate"]))
  expect_equal(unname(est$att.model["Std. Error", "treated"]), unname(ref["treated", "Std. Error"]))
})

test_that("treatments not coded 0/1 give the same results as the 0/1 treatment", {
  m <- quiet(cem("treated", LL, drop = "re78"))
  ref <- quiet(att(m, re78 ~ treated + age, data = LL))
  variants <- list(
    factor    = factor(LL$treated, labels = c("ctrl", "trt")),
    logical   = LL$treated == 1,
    character = ifelse(LL$treated == 1, "yes", "no"),
    numeric12 = LL$treated + 1)
  for(v in names(variants)){
    d <- LL
    d$treated <- variants[[v]]
    base <- tail(levels(as.factor(d$treated)), 1)
    mv <- quiet(cem("treated", d, drop = "re78", baseline.group = base))
    expect_message(utils::capture.output(est <- att(mv, re78 ~ treated + age, data = d)), "recoded")
    expect_equal(est$att.model, ref$att.model, info = v)
    expect_equal(est$TE, ref$TE, info = v)
  }
})

test_that("p-values are two-sided also for negative estimates", {
  m <- quiet(cem("treated", LL, drop = "re78"))
  d <- LL
  d$re78 <- -d$re78
  for(mod in c("linear", "linear-RE")){
    p <- quiet(att(m, re78 ~ treated, data = d, model = mod))$att.model["p-value", ]
    expect_true(all(p >= 0 & p <= 1), info = mod)
  }
  e <- quiet(att(m, re78 ~ treated, data = LL, extrapolate = TRUE))$att.model
  expect_equal(unname(e["t value", 1]), unname(e["Estimate", 1]/e["Std. Error", 1]))
})

test_that("the logistic model accepts factor outcomes and does not warn", {
  set.seed(2)
  d <- LL
  d$y <- rbinom(nrow(d), 1, plogis(-0.5 + 0.6*d$treated))
  m <- quiet(cem("treated", d, drop = c("re78", "y")))
  options(cem.glm.note.shown = NULL)
  expect_message(a <- att(m, y ~ treated, data = d, model = "logit"), "weighted likelihood")
  d2 <- d
  d2$y <- factor(d2$y, labels = c("no", "yes"))
  expect_no_warning(b <- quiet(att(m, y ~ treated, data = d2, model = "logit")))
  expect_equal(a$att.model, b$att.model)
})

test_that("the Cox model reports a hazard ratio equal to that of coxph", {
  set.seed(10)
  d <- LL
  n <- nrow(d)
  tt <- rexp(n, 0.1*exp(-0.5*d$treated))
  cc <- rexp(n, 0.03)
  d$time <- pmin(tt, cc)
  d$status <- as.numeric(tt <= cc)
  m <- quiet(cem("treated", d, drop = c("re78", "time", "status")))
  est <- quiet(att(m, Surv(time, status) ~ treated, data = d, model = "cox"))
  k <- m$w > 0
  ref <- survival::coxph(survival::Surv(time, status) ~ treated, data = d[k, ], weights = m$w[k], robust = TRUE)
  expect_equal(unname(est$att.model["Estimate", "treated"]), unname(coef(ref)))
  expect_equal(unname(est$hazard.ratio["Hazard ratio", "treated"]), unname(exp(coef(ref))))
  expect_identical(est$qoi, "hazard ratio")
  expect_output(print(est), "hazard ratio, not a SATT")
  expect_error(att(m, Surv(time, status) ~ treated, data = d, model = "cox", extrapolate = TRUE), "not available")
})

test_that("treatments with more than two levels: pairwise and baseline comparisons", {
  set.seed(5)
  d <- LL
  n <- nrow(d)
  d$T3 <- factor(sample(c("ctrl", "low", "high"), n, TRUE), levels = c("ctrl", "low", "high"))
  d$y <- 1000*(d$T3 == "low") + 2500*(d$T3 == "high") + 50*d$age + rnorm(n, 0, 1000)
  drop <- c("re78", "treated", "y")
  cp <- list(age = 4, education = 3, re74 = 2, re75 = 2)
  m <- quiet(cem("T3", d, drop = drop, baseline.group = "ctrl", cutpoints = cp))

  a <- quiet(att(m, y ~ T3, data = d, control.group = "ctrl"))
  expect_equal(colnames(a$att.model), c("low vs ctrl", "high vs ctrl"))
  # same as cem() on the two groups only, with the level as baseline
  for(k in c("low", "high")){
    sel <- d$T3 %in% c("ctrl", k)
    sub <- d[sel, ]
    sub$T3 <- droplevels(sub$T3)
    mk <- quiet(cem("T3", sub, drop = drop, baseline.group = k, cutpoints = m$breaks))
    ak <- quiet(att(mk, y ~ T3, data = sub))
    expect_equal(a$weights[[k]][sel], mk$w)
    expect_equal(unname(a$att.model[, paste(k, "vs ctrl")]), unname(ak$att.model[, "T3"]))
  }
  # the simulated effects are recovered
  expect_lt(abs(a$att.model["Estimate", "low vs ctrl"] - 1000), 400)
  expect_lt(abs(a$att.model["Estimate", "high vs ctrl"] - 2500), 400)

  b <- quiet(att(m, y ~ T3, data = d, multi = "baseline"))
  ref <- coef(summary(lm(y ~ T3, data = d, weights = m$w)))
  expect_equal(unname(b$att.model["Estimate", ]), unname(ref[c("T3low", "T3high"), "Estimate"]))

  other <- quiet(att(m, y ~ T3, data = d, control.group = "low"))
  expect_equal(colnames(other$att.model), c("ctrl vs low", "high vs low"))
  expect_error(att(m, y ~ T3, data = d, control.group = "zzz"), "must be one of the groups")
  expect_error(att(m, y ~ T3, data = d, extrapolate = TRUE), "not available")

  # a numeric treatment is a linear dose
  dn <- d
  dn$T3 <- as.numeric(d$T3) - 1
  mn <- quiet(cem("T3", dn, drop = drop, baseline.group = "0", cutpoints = cp))
  expect_message(utils::capture.output(e <- att(mn, y ~ T3, data = dn)), "dose")
  expect_true(isTRUE(e$dose))
  expect_null(e$TE)
})

test_that("the Cox model does not need the survival package attached", {
  # survival before 3.8-1 looks for Surv() only in the environment of
  # the formula: att() makes it visible
  f <- Surv(time, status) ~ treated
  g <- surv.formula(f)
  e <- environment(g)
  expect_false(identical(e, environment(f)))
  expect_identical(parent.env(e), environment(f))
  expect_identical(g[[2]], f[[2]])
  if (!("package:survival" %in% search())) {
    expect_true(exists("Surv", envir = e, inherits = FALSE))
    expect_identical(get("Surv", envir = e), survival::Surv)
  }
  # a function of the user with the same name is not masked
  Surv <- function(...) stop("mine")
  h <- surv.formula(y ~ x)
  expect_false(exists("Surv", envir = environment(h), inherits = FALSE))
  expect_true(exists("strata", envir = environment(h), inherits = FALSE) ||
                "package:survival" %in% search())
})


test_that("the standard error of the linear-RE model is the one of lme()", {
  data(LL, package = "cem")
  m <- quiet(cem("treated", LL, drop = "re78"))
  a <- quiet(att(m, re78 ~ treated, data = LL, model = "linear-RE"))
  d <- LL[m$matched, ]
  d$strata <- factor(m$mstrata[m$matched])
  l <- nlme::lme(re78 ~ treated, data = d, random = ~ treated | strata,
                 control = nlme::lmeControl(maxIter = 1000, opt = "optim"))
  se <- summary(l)$tTable["treated", "Std.Error"]
  expect_equal(unname(a$att.model["Std. Error", "treated"]), se, tolerance = 1e-3)
})
