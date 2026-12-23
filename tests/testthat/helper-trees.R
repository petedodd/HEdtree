## a small labelled tree: start -> (a -> (a1, a2), b)
make_tree <- function() {
  tree <- data.tree::Node$new("start")
  a <- tree$AddChild("a")
  tree$AddChild("b")
  a$AddChild("a1")
  a$AddChild("a2")
  ## values are in the order start, a, a1, a2, b
  tree$Set(p = c("1", "pa", "pa1", "1-pa1", "1-pa"))
  tree$Set(cost = c("0", "ca", "ca1", "0", "cb"))
  tree$Set(qol = c("0", "0", "q1", "q1*q2", "1"))
  tree$Set(check = c(0, 0, 1, 1, 1))
  tree$Set(alive = c(0, 0, 1, 0, 1))
  tree
}

make_data <- function() {
  data.frame(
    pa = c(0.1, 0.5), pa1 = c(0.3, 0.9),
    ca = c(1, 2), ca1 = c(3, 4), cb = c(5, 6),
    q1 = c(0.5, 0.6), q2 = c(0.7, 0.8)
  )
}

node_names <- function(tree) unname(tree$Get("name"))

timed_tree <- function() {
  tree <- make_tree()
  tree$Set(T = c("0", "ta", "ta1", "ta2", "tb"))
  tree
}

## as above, with labels that are decimals or calculations
awkward_tree <- function() {
  tree <- timed_tree()
  tree$Set(p = c("1", "0.5", "(1-pb)*exp(-decay)", "p.x", "1-0.5"))
  tree$Set(T = c("0", "2.5", "1/rate", "ta/2", "tb"))
  tree$Set(cost = c("0", "c1+c2", "c1/2", "1.5", "pb*cb"))
  tree
}

## values of the derivatives in scalar odin code
eval_derivs <- function(eqns, values) {
  eqns <- grep("^deriv", eqns, value = TRUE)
  res <- vapply(eqns, function(x) eval(parse(text = sub(".*<- ", "", x)), values), 0)
  names(res) <- sub("^deriv\\((.*)\\) <- .*", "\\1", eqns)
  res
}
