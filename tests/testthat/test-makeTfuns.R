test_that("getAQ gives a string that evaluates to the tree mean", {
  dat <- make_data()
  expected <- with(dat, pa * (ca + pa1 * ca1) + (1 - pa) * cb)
  txt <- getAQ(make_tree(), "cost")
  expect_type(txt, "character")
  expect_equal(eval(parse(text = txt), dat), expected)
  expect_identical(getAQ(make_tree()), txt)
})

test_that("getAQ reports a missing probability", {
  tree <- make_tree()
  tree$a$p <- NULL
  expect_error(getAQ(tree, "cost"), "Probability not found for node:a")
})

test_that("makeTfuns returns named functions giving tree means", {
  dat <- make_data()
  funs <- makeTfuns(make_tree(), qnt = c("cost", "qol", "check"))
  expect_named(funs, c("costfun", "qolfun", "checkfun"))
  expect_equal(funs$costfun(dat), with(dat, pa * (ca + pa1 * ca1) + (1 - pa) * cb))
  expect_equal(
    funs$qolfun(dat),
    with(dat, pa * (pa1 * q1 + (1 - pa1) * q1 * q2) + (1 - pa))
  )
  expect_equal(funs$checkfun(dat), c(1, 1))
  expect_named(makeTfuns(make_tree()), c("costfun", "qolfun"))
})

test_that("appendResults adds a column for each function", {
  dat <- make_data()
  funs <- makeTfuns(make_tree(), qnt = c("cost", "check"))
  res <- appendResults(dat, funs, verbose = FALSE)
  expect_named(res, c(names(dat), "cost", "check"))
  expect_equal(res$cost, funs$costfun(dat))
  expect_silent(one <- appendResults(dat, funs, nmz = "check", verbose = FALSE))
  expect_named(one, c(names(dat), "check"))
  expect_output(appendResults(dat, funs), "Calculating answers for")
})
