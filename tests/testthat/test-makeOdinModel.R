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

test_that("quantities do not repeat equations for nodes with several children", {
  plain <- makeOdinModel(timed_tree())$EQNS
  eqns <- makeOdinModel(timed_tree(), quants = "cost")$EQNS
  expect_equal(anyDuplicated(eqns), 0)
  expect_setequal(eqns[seq_along(plain)], plain)
  ## one term for each of the 4 nodes, so costs are counted once
  cost <- grep("^deriv\\(cost\\)", eqns, value = TRUE)
  expect_equal(
    cost,
    "deriv(cost) <- ca * 0+ca1 * N1.1*(pa1)/(ta)+0 * N1.1*(1-pa1)/(ta)+cb * 0"
  )
})
