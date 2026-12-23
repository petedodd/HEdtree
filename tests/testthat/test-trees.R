test_that("text and org files are read as trees", {
  org <- tempfile()
  txt <- tempfile()
  on.exit(unlink(c(org, txt)))
  writeLines(c("a comment", "* top", "** A", "*** A1", "** B "), org)
  writeLines(c("top", "\tA", "\t\tA1", "\tB"), txt)
  nodes <- c("top", "A", "A1", "B")
  expect_equal(org2LoL(org), list(top = list(A = list(A1 = list()), B = list())))
  expect_equal(orgAns0(nodes, 1, c(1, 2, 3, 2)), org2LoL(org))
  expect_equal(node_names(org2tree(org)), nodes)
  expect_equal(node_names(txt2tree(txt)), nodes)
  ## MSorg2tree keeps the extra top node
  expect_equal(node_names(MSorg2tree(txt)), c("Root", nodes))
  expect_equal(node_names(top(MSorg2tree(txt))), nodes)
})

test_that("MergeByName adds subtrees to matching nodes", {
  sub <- data.tree::Node$new("sub")
  sub$AddChild("x")
  sub$AddChild("y")
  tree <- make_tree()
  MergeByName(tree, sub, "a")
  expect_equal(names(tree$a$children), c("a1", "a2", "x", "y"))
  ## a is not a leaf, b is
  tree <- make_tree()
  MergeByName(tree, sub, "a", leavesonly = TRUE)
  expect_equal(tree$totalCount, 5)
  MergeByName(tree, sub, "b", leavesonly = TRUE)
  expect_equal(names(tree$b$children), c("x", "y"))
})

test_that("MergeByName can ignore case", {
  sub <- data.tree::Node$new("sub")
  sub$AddChild("x")
  tree <- make_tree()
  MergeByName(tree, sub, "B")
  expect_equal(tree$totalCount, 5)
  MergeByName(tree, sub, "B", usecase = FALSE)
  expect_equal(names(tree$b$children), "x")
  MergeByName(tree, sub, "A", usecase = FALSE, leavesonly = TRUE)
  expect_equal(tree$totalCount, 6)
})

test_that("PruneByOutcome keeps routes to chosen leaves only", {
  tree <- make_tree()
  expect_equal(node_names(PruneByOutcome(tree, "alive")), c("start", "a", "a1", "b"))
  expect_equal(node_names(PruneByOutcome(tree, "alive", negate = TRUE)), c("start", "a", "a2"))
  ## the input is unchanged
  expect_equal(tree$totalCount, 5)
})

test_that("PruneByOutcome only needs outcomes on leaves, and says which are missing", {
  tree <- make_tree()
  tree$alive <- NULL
  tree$a$alive <- NA
  expect_equal(node_names(PruneByOutcome(tree, "alive")), c("start", "a", "a1", "b"))
  tree$a$a2$alive <- NULL
  expect_error(PruneByOutcome(tree, "alive"), "'alive' for leaves: start/a/a2", fixed = TRUE)
  expect_error(PruneByOutcome(tree, "alive", negate = TRUE), "start/a/a2", fixed = TRUE)
})

test_that("labels can be set from data and written to file", {
  tree <- make_tree()
  LabelFromData(tree, data.frame(z = 1:5, w = letters[1:5]))
  expect_equal(unname(tree$Get("z")), 1:5)
  expect_equal(unname(tree$Get("w")), letters[1:5])
  fn <- tempfile(fileext = ".csv")
  on.exit(unlink(fn))
  tree2file(tree, fn, "p", "z")
  res <- read.csv(fn)
  expect_named(res, c("levelName", "p", "z"))
  expect_equal(res$p, unname(tree$Get("p")))
})

test_that("parameters are listed and can be used to make test data", {
  parms <- showParmz(make_tree())
  expect_setequal(parms$vars, c("pa", "pa1", "ca", "ca1", "cb", "q1"))
  expect_setequal(parms$calcs, c("1-pa", "1-pa1", "q1*q2"))
  all_parms <- showAllParmz(make_tree())
  expect_setequal(all_parms, c("pa", "pa1", "ca", "ca1", "cb", "q1", "q2"))
  tree <- make_tree()
  tree$Set(qaly = c("0", "0", "LE", "LE-loss", "0"))
  expect_setequal(showAllParmz(tree, parmz = "qaly"), c("LE", "loss"))
  dat <- makeTestData(10, all_parms)
  expect_equal(nrow(dat), 10)
  expect_setequal(names(dat), c("id", all_parms))
  expect_equal(makeTfuns(make_tree(), "check")$checkfun(dat), rep(1, 10))
})

test_that("simulate conserves numbers down the tree", {
  tree <- make_tree()
  set.seed(1)
  simulate(tree, 1000, list(pa = 0.4, pa1 = 0.5))
  expect_equal(tree$N, 1000)
  expect_equal(tree$a$N + tree$b$N, 1000)
  expect_equal(tree$a$a1$N + tree$a$a2$N, tree$a$N)
})

test_that("runningprobs gives the probability of reaching each node", {
  tree <- make_tree()
  runningprobs(tree)
  pr <- sapply(tree$Get("runningprob"), function(x) {
    eval(parse(text = x), list(pa = 0.4, pa1 = 0.5))
  })
  expect_equal(unname(pr), c(1, 0.4, 0.2, 0.2, 0.6))
})

test_that("plotter returns a graph showing the labels", {
  skip_if_not_installed("DiagrammeR")
  graph <- plotter(make_tree())
  expect_s3_class(graph, "grViz")
  expect_match(graph$x$diagram, "pa1", fixed = TRUE)
  plain <- plotter(make_tree(), varz = "name", edgelabel = FALSE)
  expect_no_match(plain$x$diagram, "pa1", fixed = TRUE)
})
