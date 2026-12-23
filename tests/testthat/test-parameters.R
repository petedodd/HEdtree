test_that("parse.parmtable gives matching r, d and q functions", {
  tab <- data.frame(
    NAME = c("ln", " n ", "b", "g", "e"),
    DIST = c("LN(0.5,0.2)", "N(-1, 2)", "B(3,4)", "G(2,5)", "E(3)")
  )
  parms <- parse.parmtable(tab)
  expect_named(parms, c("ln", "n", "b", "g", "e"))
  pr <- c(0.1, 0.5, 0.9)
  expect_equal(parms$ln$q(pr), qlnorm(pr, 0.5, 0.2))
  expect_equal(parms$n$q(pr), qnorm(pr, -1, 2))
  expect_equal(parms$b$q(pr), qbeta(pr, 3, 4))
  expect_equal(parms$g$q(pr), qgamma(pr, shape = 2, scale = 5))
  expect_equal(parms$e$q(pr), qexp(pr, 3))
  expect_equal(parms$g$d(pr), dgamma(pr, shape = 2, scale = 5))
  set.seed(1)
  draws <- parms$b$r(5)
  set.seed(1)
  expect_equal(draws, rbeta(5, 3, 4))
})

test_that("parse.parmtable reads fixed values, vectors and matrices", {
  tab <- data.frame(
    NAME = c("k", "neg", "vec", "mat"),
    DIST = c("10", "-1e-3", "[1,2,3]", "[[1,2],[3,4]]")
  )
  parms <- parse.parmtable(tab)
  expect_equal(parms$k, 10)
  expect_equal(parms$neg, -0.001)
  expect_equal(parms$vec, 1:3)
  expect_equal(parms$mat, matrix(1:4, 2, byrow = TRUE))
})

mvn_table <- data.frame(
  NAME = c("k", "acc:mn", "acc:sg", "b"),
  DIST = c("10", "MVN:[0,2]", "MVN:[[1,-0.5],[-0.5,1]]", "B(3,4)")
)

test_that("multivariate normals are parsed and sampled into named columns", {
  parms <- parse.parmtable(mvn_table)
  expect_named(parms, c("k", "acc", "b"))
  expect_equal(parms$acc$mn, c(0, 2))
  expect_equal(parms$acc$sg, matrix(c(1, -0.5, -0.5, 1), 2))
  psa <- makePSA(7, parms, dbls = list(c("sens", "spec")))
  expect_s3_class(psa, "data.table")
  expect_named(psa, c("k", "sens", "spec", "b"))
  expect_equal(nrow(psa), 7)
  expect_equal(psa$k, rep(10, 7))
})

test_that("parse.parmtable test mode writes plots and a summary", {
  dir <- tempfile("parmtable")
  on.exit(unlink(dir, recursive = TRUE))
  tab <- data.frame(NAME = c("n", "k"), DIST = c("N(0,1)", "10"))
  parse.parmtable(tab, testdir = dir, tgphfmt = "pdf")
  expect_setequal(list.files(dir), c("n.pdf", "out_parmtable.csv"))
  res <- read.csv(file.path(dir, "out_parmtable.csv"))
  expect_equal(res$parm, "n")
  expect_equal(res$hi, 0.674)
})

test_that("parse.parmtable test mode copes with no distributions to report", {
  dir <- tempfile("parmtable")
  on.exit(unlink(dir, recursive = TRUE))
  tab <- data.frame(NAME = c("k", "vec"), DIST = c("10", "[1,2,3]"))
  parms <- parse.parmtable(tab, testdir = dir)
  expect_equal(parms$k, 10)
  expect_equal(list.files(dir), "out_parmtable.csv")
  res <- read.csv(file.path(dir, "out_parmtable.csv"))
  expect_equal(nrow(res), 0)
  expect_named(res, c("parm", "mid", "lo", "hi", "qrng", "mqrng"))
})

test_that("parse.parmtable accepts a data.table", {
  parms <- parse.parmtable(data.table::as.data.table(mvn_table))
  expect_named(parms, c("k", "acc", "b"))
  expect_equal(parms$k, 10)
  expect_equal(parms$b$q(0.5), qbeta(0.5, 3, 4))
})

test_that("makePSA explains what is wrong with its input", {
  parms <- parse.parmtable(mvn_table)
  expect_error(makePSA(2, parms), "jointly generated parameters: acc")
  ## pairs alone are still allowed without names
  expect_equal(dim(makePSA(2, parms["acc"])), c(2, 2))
  expect_error(makePSA(2, list(k = 1, vec = 1:3)), "'vec' is a vector or matrix")
})

test_that("moment matching recovers the mean and variance", {
  ab <- getAB(0.6, 0.02)
  expect_equal(ab$a / (ab$a + ab$b), 0.6)
  expect_equal(ab$a * ab$b / ((ab$a + ab$b)^2 * (ab$a + ab$b + 1)), 0.02)
  for (med in c(TRUE, FALSE)) {
    ln <- getLNparms(2, 3, med = med)
    centre <- if (med) exp(ln$mu) else exp(ln$mu + ln$sig^2 / 2)
    expect_equal(centre, 2)
    expect_equal((exp(ln$sig^2) - 1) * exp(2 * ln$mu + ln$sig^2), 3)
  }
})

test_that("values are extracted from bracketed ranges", {
  x <- c("0.6 (0.3,0.9)", "12 (3 - 20)", "1.5(1-2)")
  expect_equal(midpnt(x), c(0.6, 12, 1.5))
  expect_equal(lopnt(x), c(0.3, 3, 1))
  expect_equal(hipnt(x), c(0.9, 20, 2))
  expect_equal(trm(" a b "), "ab")
})

test_that("ranges can include negative numbers and exponents", {
  x <- c("-1 (-2,-0.5)", "1 (-2 - 3)", "-1 (-2 - -0.5)", "-1(-2--0.5)", "0.01 (1e-3, 2E-2)")
  expect_equal(midpnt(x), c(-1, 1, -1, -1, 0.01))
  expect_equal(lopnt(x), c(-2, -2, -2, -2, 0.001))
  expect_equal(hipnt(x), c(-0.5, 3, -0.5, -0.5, 0.02))
  expect_equal(lopnt(c(NA, "0.5")), c(NA, 0.5))
})

test_that("logit and ilogit are inverses", {
  p <- c(0.1, 0.5, 0.99)
  expect_equal(logit(p), qlogis(p))
  expect_equal(ilogit(logit(p)), p)
})
