timed_tree <- function() {
  tree <- make_tree()
  tree$Set(T = c("0", "ta", "ta1", "ta2", "tb"))
  tree
}

test_that("makeOdinModel writes an equation for each node below the root", {
  res <- makeOdinModel(timed_tree())
  expect_named(res, c("odata", "pmz", "EQNS"))
  expect_true("initial(N1.1.1) <- 0" %in% res$EQNS)
  expect_true("deriv(N1.1.1) <- N1.1*(pa1)/(ta) - N1.1.1/(ta1)" %in% res$EQNS)
  expect_true(all(c("pa <- user()", "ta1 <- user()") %in% res$EQNS))
  expect_equal(sum(grepl("^deriv", res$EQNS)), 4)
})

test_that("makeOdinModel handles arrays and extra quantities", {
  res <- makeOdinModel(timed_tree(), dimensions = c(2, 3), quants = "cost")
  expect_true("dim(N1.1.1) <- c(2,3)" %in% res$EQNS)
  expect_true("pa1[,] <- user()" %in% res$EQNS)
  expect_true("ta <- user()" %in% res$EQNS)
  expect_true("initial(cost[,]) <- 0" %in% res$EQNS)
  res <- makeOdinModel(timed_tree(), dimensions = c(2, 3), times.array = TRUE)
  expect_true("ta[,] <- user()" %in% res$EQNS)
})

test_that("nodes with zero time have no outflow", {
  tree <- timed_tree()
  tree$b$T <- "0"
  res <- makeOdinModel(tree)
  expect_true("deriv(N1.2) <- 0 - 0" %in% res$EQNS)
  expect_false(any(grepl("/(0)", res$EQNS, fixed = TRUE)))
})
