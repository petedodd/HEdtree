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

## the names declared as inputs
inputs <- function(eqns) sub("(\\[,*\\])? *<- user\\(\\)$", "", grep("user\\(\\)$", eqns, value = TRUE))

test_that("only names are declared as inputs, and only once", {
  eqns <- makeOdinModel(awkward_tree(), quants = "cost")$EQNS
  expect_setequal(inputs(eqns), c("pb", "decay", "p.x", "rate", "ta", "tb", "c1", "c2", "cb"))
  expect_equal(anyDuplicated(inputs(eqns)), 0)
  ## no parameters at all
  tree <- timed_tree()
  tree$Set(p = 0.5, T = 2)
  expect_length(inputs(makeOdinModel(tree)$EQNS), 0)
})

test_that("array brackets are added to whole names within calculations", {
  tree <- awkward_tree()
  tree$b$p <- "p"
  eqns <- makeOdinModel(tree, dimensions = c(2, 3), times.array = TRUE, quants = "cost")$EQNS
  expect_true(
    "deriv(N1.1.1[,]) <- N1.1[i,j]*((1-pb[i,j])*exp(-decay[i,j]))/(2.5) - N1.1.1[i,j]/(1/rate[i,j])" %in% eqns
  )
  expect_true(any(grepl("(p.x[i,j])", eqns, fixed = TRUE)))
  expect_true(any(grepl("pb[i,j]*cb", eqns, fixed = TRUE)))
})

test_that("quantities that are sums are multiplied as a whole", {
  tree <- timed_tree()
  tree$a$a1$cost <- "c1+c2"
  eqns <- makeOdinModel(tree, quants = "cost")$EQNS
  expect_match(grep("^deriv\\(cost\\)", eqns, value = TRUE), "(c1+c2) * N1.1*(pa1)/(ta)", fixed = TRUE)
})

flow_values <- list(
  care = 0.5, I = 100, pa = 0.3, pa1 = 0.6, t0 = 2, ta = 3, ta1 = 4, ta2 = 5, tb = 6,
  N1 = 10, N1.1 = 20, N1.1.1 = 30, N1.1.2 = 40, N1.2 = 50
)

test_that("rootinflow enters at the root and everyone is accounted for", {
  tree <- timed_tree()
  tree$T <- "t0"
  res <- makeOdinModel(tree, rootinflow = "care*I")
  expect_true("initial(N1) <- 0" %in% res$EQNS)
  expect_true("deriv(N1) <- care*I - N1/(t0)" %in% res$EQNS)
  expect_equal(anyDuplicated(res$EQNS), 0)
  ## care and I belong to the wider model
  expect_setequal(inputs(res$EQNS), c("pa", "pa1", "t0", "ta", "ta1", "ta2", "tb"))
  rates <- eval_derivs(res$EQNS, flow_values)
  expect_equal(rates[["N1.1"]], 0.3 * 10 / 2 - 20 / 3)
  expect_equal(rates[["N1.2"]], 0.7 * 10 / 2 - 50 / 6)
  ## in from the wider model, out from the 3 leaves
  expect_equal(sum(rates), 0.5 * 100 - 30 / 4 - 40 / 5 - 50 / 6)
})

test_that("rootinflow goes straight to the children if the root has no time", {
  with_zero <- timed_tree()
  missing_time <- timed_tree()
  missing_time$T <- NULL
  for (tree in list(with_zero, missing_time)) {
    res <- makeOdinModel(tree, rootinflow = "care*I")
    expect_false(any(grepl("(N1)", res$EQNS, fixed = TRUE)))
    rates <- eval_derivs(res$EQNS, flow_values)
    expect_equal(rates[["N1.1"]], 0.3 * 50 - 20 / 3)
    expect_equal(sum(rates), 50 - 30 / 4 - 40 / 5 - 50 / 6)
  }
})

test_that("rootinflow works with quantities, sums, repeated names and arrays", {
  tree <- timed_tree()
  tree$T <- "t0"
  tree$cost <- "c0"
  values <- c(flow_values, c0 = 2, ca = 3, ca1 = 5, cb = 7, births = 1)
  res <- makeOdinModel(tree, rootinflow = "care*I+births", quants = "cost")
  cost <- 2 * 51 + 3 * 0.3 * 10 / 2 + 5 * 0.6 * 20 / 3 + 7 * 0.7 * 10 / 2
  expect_equal(eval_derivs(res$EQNS, values)[["cost"]], cost)
  ## nodes with the same name in different places
  tree$b$AddChild("a1", p = "1", T = "ta1", cost = "0")
  res <- makeOdinModel(tree, rootinflow = "care*I")
  rates <- eval_derivs(res$EQNS, c(flow_values, N1.2.1 = 60))
  expect_equal(rates[["N1.2.1"]], 50 / 6 - 60 / 4)
  expect_equal(sum(rates), 50 - 30 / 4 - 40 / 5 - 60 / 4)
  res <- makeOdinModel(tree, rootinflow = "care*I[i,j]", dimensions = c(2, 3))
  expect_true("deriv(N1[,]) <- care*I[i,j] - N1[i,j]/(t0)" %in% res$EQNS)
  expect_true("dim(N1) <- c(2,3)" %in% res$EQNS)
})

test_that("a tree within a wider model runs in odin and conserves people", {
  skip_if_not_installed("odin")
  tree <- timed_tree()
  tree$T <- "t0"
  model <- makeOdinModel(tree, rootinflow = "care*I")
  out <- model$odata$outrates[model$odata$oname %in% c("N1.1.1", "N1.1.2", "N1.2")]
  wider <- c(
    "care <- user()", "initial(I) <- 100", "initial(R) <- 0", "deriv(I) <- -care*I",
    paste("deriv(R) <-", paste(out, collapse = " + "))
  )
  gen <- suppressMessages(odin::odin_(c(wider, model$EQNS), target = "r", verbose = FALSE))
  run <- gen$new(care = 0.5, pa = 0.3, pa1 = 0.6, t0 = 2, ta = 3, ta1 = 4, ta2 = 5, tb = 6)$run(0:200)
  expect_equal(unname(rowSums(run[, -1])), rep(100, 201), tolerance = 1e-5)
  expect_equal(run[[201, "R"]], 100, tolerance = 1e-3)
})
