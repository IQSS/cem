data(LL)
data(LeLonde)

test_that("cem returns matched units and weights for the Lalonde data", {
  m <- quiet(cem("treated", LL, drop = "re78"))
  expect_s3_class(m, "cem.match")
  expect_equal(unname(m$tab["Matched", ]), c(222, 163))
  expect_true(all(m$w[m$matched & LL$treated == 1] == 1))
  expect_true(all(m$w[!m$matched] == 0))
  # the weights of the controls sum to the number of matched controls
  expect_equal(sum(m$w[LL$treated == 0]), 222)
})

test_that("an empty matching solution gives a warning, not an error", {
  set.seed(12345)
  d <- data.frame(matrix(abs(round(rnorm(60*8))), 60, 8))
  d$tr <- rbinom(60, 1, 0.5)
  expect_warning(m <- quiet(cem("tr", d, keep.all = TRUE)), "No matched units")
  expect_equal(sum(m$matched), 0)
  expect_true(all(m$w == 0))
  expect_equal(unname(m$tab["Matched", ]), c(0, 0))
  d$y <- rnorm(60)
  expect_error(quiet(att(m, y ~ tr, data = d)), "no matched units")
})

test_that("character covariates are treated as factors", {
  d <- na.omit(LeLonde)
  dc <- d
  dc$q1 <- as.character(dc$q1)
  mf <- quiet(cem("treated", d, drop = "re78"))
  mc <- quiet(cem("treated", dc, drop = "re78"))
  expect_equal(mc$strata, mf$strata)
  expect_equal(mc$w, mf$w)
  # the variable is actually used in the matching
  d0 <- d
  d0$q1 <- NULL
  m0 <- quiet(cem("treated", d0, drop = "re78"))
  expect_false(isTRUE(all.equal(m0$tab, mc$tab)))
  expect_equal(quiet(imbalance(dc$treated, dc, drop = c("treated", "re78")))$tab,
               quiet(imbalance(d$treated, d, drop = c("treated", "re78")))$tab)
})

test_that("the univariate L1 of numeric variables is computed on the original data", {
  im <- imbalance(LL$treated, LL, drop = c("treated", "re78"))
  for(v in c("age", "education", "re74", "re75", "black"))
    expect_equal(im$tab[v, "L1"], manual_L1(LL[[v]], LL$treated, im$L1$breaks[[v]]))
  expect_gt(im$tab["re74", "L1"], 0.01)
  # with the cem weights
  m <- quiet(cem("treated", LL, drop = "re78"))
  imw <- imbalance(LL$treated, LL, drop = c("treated", "re78"), weights = m$w)
  k <- m$w > 0
  expect_equal(imw$tab["re74", "L1"],
               manual_L1(LL$re74[k], LL$treated[k], imw$L1$breaks$re74, m$w[k]))
})

test_that("imbalance checks its arguments and uses notes instead of warnings", {
  expect_error(imbalance(LL$treated[-1], LL), "one element for each row")
  d <- LL
  set.seed(1)
  d$g3 <- sample(1:3, nrow(d), TRUE)
  expect_message(im <- imbalance(d$g3, d, drop = c("g3", "re78")), "more than 2 groups")
  expect_null(im$tab)
})

test_that("multiply imputed data: one solution, proper weights and imbalance", {
  set.seed(1)
  d <- LeLonde
  imp <- lapply(1:3, function(k){
    x <- d
    for(v in names(x)){
      mis <- is.na(x[[v]])
      if(any(mis)) x[[v]][mis] <- sample(x[[v]][!mis], sum(mis), TRUE)
    }
    x
  })
  m <- quiet(cem("treated", datalist = imp, data = d, drop = "re78", eval.imbalance = TRUE))
  expect_s3_class(m, "cem.match.list")
  expect_equal(m[[1]]$w, m[[3]]$w)
  w <- m[[1]]$w
  expect_equal(sum(w[d$treated == 0]), unname(m[[1]]$tab["Matched", "G0"]))
  expect_true("q1" %in% rownames(m[[1]]$imbalance$tab))
  est <- quiet(att(m, re78 ~ treated, data = imp))
  p <- est$att.model["p-value", ]
  expect_true(all(p >= 0 & p <= 1))
})

test_that("a grouping absent from a subset leaves other categories distinct", {
  d <- data.frame(tr = c(0, 1, 0, 1), x = c("a", "a", "b", "c"))
  ref <- quiet(cem("tr", d))
  expect_equal(ref$matched, c(TRUE, TRUE, FALSE, FALSE))
  for (groups in list(list(c("d", "e")), list())) {
    m <- quiet(cem("tr", d, grouping = list(x = groups)))
    expect_identical(m$matched, ref$matched)
    expect_equal(m$w, ref$w)
  }

  # Grouping two categories that are present still creates a second match.
  m <- quiet(cem("tr", d, grouping = list(x = list(c("b", "c")))))
  expect_true(all(m$matched))
})

test_that("balanced treatment groups keep one index vector per group", {
  d <- data.frame(tr = c(0, 1, 0, 1), x = c("a", "a", "b", "b"))
  m <- quiet(cem("tr", d))
  imp <- quiet(cem("tr", data = d, datalist = list(d, d)))
  for (fit in list(m, imp[[1]], imp[[2]])) {
    expect_identical(fit$group.idx, list(G0 = c(1L, 3L), G1 = c(2L, 4L)))
    expect_identical(fit$group.len, c(G0 = 2L, G1 = 2L))
  }
})

test_that("levels of the treatment without observations are not groups", {
  # GitHub issue #27
  d <- data.frame(tr = factor(c(0, 1, 0, 1), levels = c(0, 1, 2)),
                  x = c("a", "a", "b", "b"))
  expect_message(m <- cem("tr", d), "no observations for the level")
  expect_equal(sum(m$matched), 4)
  expect_equal(m$g.names, c("0", "1"))
  expect_equal(m$w, rep(1, 4))

  data(LL, package = "cem", envir = environment())
  LL3 <- LL
  LL3$treated <- factor(LL3$treated, levels = c(0, 1, 2))
  m0 <- quiet(cem("treated", LL, drop = "re78"))
  m3 <- quiet(cem("treated", LL3, drop = "re78"))
  expect_identical(m3$matched, m0$matched)
  expect_equal(m3$w, m0$w)
  expect_equal(m3$imbalance$L1$L1, m0$imbalance$L1$L1)
  expect_equal(m3$imbalance$tab, m0$imbalance$tab)
  # the measures of imbalance called directly
  i0 <- quiet(imbalance(LL$treated, LL, drop = c("treated", "re78")))
  i3 <- quiet(imbalance(LL3$treated, LL, drop = c("treated", "re78")))
  expect_equal(i3$L1$L1, i0$L1$L1)
  expect_equal(i3$tab, i0$tab)
  br <- i0$L1$breaks
  expect_equal(L1.meas(LL3$treated, LL, drop = c("treated", "re78"), breaks = br)$L1,
               L1.meas(LL$treated, LL, drop = c("treated", "re78"), breaks = br)$L1)
  # att() on the data with the empty level
  a0 <- quiet(att(m0, re78 ~ treated, data = LL))
  a3 <- quiet(att(m3, re78 ~ treated, data = LL3))
  expect_equal(a3$att.model, a0$att.model)
  # imputed data: one message
  expect_message(ml <- cem("treated", datalist = list(LL3, LL3), drop = "re78"),
                 "no observations for the level")
  expect_equal(ml[[1]]$g.names, c("0", "1"))
  expect_gt(sum(ml[[1]]$matched), 0)
})

