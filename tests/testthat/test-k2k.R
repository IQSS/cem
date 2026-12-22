data(LL)

test_that("k2k gives the same number of treated and control units", {
  m <- quiet(cem("treated", LL, drop = "re78", keep.all = TRUE))
  set.seed(1)
  k <- quiet(k2k(m, LL))
  expect_equal(unname(k$tab["Matched", 1]), unname(k$tab["Matched", 2]))
  expect_true(all(k$w[k$matched] == 1))
  expect_true(all(k$matched <= m$matched))
  # one treated and one control unit in each matched set
  tb <- table(k$k2k.sets, LL$treated)
  expect_true(all(tb == 1))
})

test_that("cem(k2k=TRUE, method=) uses the distances on the original data", {
  m <- quiet(cem("treated", LL, drop = "re78", keep.all = TRUE))
  a <- quiet(cem("treated", LL, drop = "re78", k2k = TRUE, method = "euclidean"))
  b <- quiet(k2k(m, LL, "euclidean"))
  expect_identical(a$matched, b$matched)
  # nearest neighbours are closer than random pairs
  X <- as.matrix(LL[, m$vars])
  dmean <- function(k) mean(sapply(split(seq_len(nrow(LL)), k$k2k.sets), function(i) sqrt(sum((X[i[1], ] - X[i[2], ])^2))))
  set.seed(2)
  expect_lt(dmean(b), dmean(quiet(k2k(m, LL))))
})

test_that("k2k with ratio gives 1:ratio matched sets inside the strata", {
  m <- quiet(cem("treated", LL, drop = "re78", keep.all = TRUE,
                 cutpoints = list(age = 3, education = 3, re74 = 2, re75 = 2)))
  for(r in 2:3){
    k <- quiet(k2k(m, LL, "euclidean", ratio = r))
    tb <- table(k$k2k.sets, LL$treated)
    expect_true(all(tb[, "1"] == 1))
    expect_true(all(tb[, "0"] == r))
    expect_equal(unname(k$tab["Matched", "G0"]), r*unname(k$tab["Matched", "G1"]))
    # all the units of a set are in the same stratum
    s <- tapply(m$strata[k$matched], k$k2k.sets[k$matched], function(x) length(unique(x)))
    expect_true(all(s == 1))
    # as many sets as possible
    st <- table(m$mstrata, LL$treated)
    expect_equal(nrow(tb), sum(pmin(st[, "1"], floor(st[, "0"]/r))))
    expect_true(all(k$w[k$matched] == 1))
  }
  a <- quiet(cem("treated", LL, drop = "re78", k2k = TRUE, method = "euclidean", k2k.ratio = 2,
                 cutpoints = list(age = 3, education = 3, re74 = 2, re75 = 2)))
  b <- quiet(k2k(m, LL, "euclidean", ratio = 2))
  expect_identical(a$k2k.sets, b$k2k.sets)
  expect_error(k2k(m, LL, ratio = 1.5), "positive integer")
  expect_warning(e <- quiet(k2k(m, LL, ratio = 500)), "no units are retained")
  expect_equal(sum(e$matched), 0)
})
