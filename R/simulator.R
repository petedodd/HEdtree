##' Simulate numbers on the tree
##'
##' This is for simulating numbers from studies.
##' The tree can be converted afterwards with something like
##'
##' \code{ToDataFrameTable(tree, "pathString", "N")}
##'
##' which is part of the data.tree package. The name masks
##' \code{\link[stats]{simulate}} when HEdtree is attached; that can still be
##' used as \code{stats::simulate}.
##'
##' @param tree input tree
##' @param N integer inflow
##' @param P list of data.frame/table row of parameters
##' @return Used for its side effect of setting \code{N} on each node of
##'  \code{tree}
##' @examples
##' tree <- data.tree::Node$new("start")
##' tree$AddChild("treated", p = "p.treat", cost = "c.drug", qol = "0.9")
##' tree$AddChild("untreated", p = "1-p.treat", cost = "0", qol = "0.7")
##' tree$Set(p = "1", cost = "0", qol = "0", filterFun = data.tree::isRoot)
##' simulate(tree, N = 100, P = list(p.treat = 0.2))
##' print(tree, "p", "N")
##' @author Pete Dodd
##' @export
simulate <- function(tree, # tree
                     N, # inflow
                     P) { # parameters
  tree$N <- N
  nk <- length(tree$children)
  if (nk > 0) {
    pz <- rep(0, nk)
    for (i in 1:nk) {
      txt <- tree$children[[i]]$p
      pz[i] <- eval(parse(text = txt), envir = P)
    }
    Nz <- c(rmultinom(1, N, pz)) # how many flow into each branch
    for (i in 1:nk) {
      simulate(tree$children[[i]], Nz[i], P)
    }
  }
}


#'
runningprobs0 <- function(tree, rp) {
  txt <- paste0("(", rp, ")*(", tree$p, ")")
  tree$runningprob <- txt
  nk <- length(tree$children)
  if (nk > 0) {
    for (i in 1:nk) {
      runningprobs0(tree$children[[i]], txt)
    }
  }
}

##' Attach probabilities of reaching each node
##'
##' The probabilities are strings to be evaluated given parameter values.
##'
##' @param tree input tree
##' @return Used for its side effect of setting \code{runningprob} on each node
##'  of \code{tree}
##' @examples
##' tree <- data.tree::Node$new("start")
##' tree$AddChild("treated", p = "p.treat", cost = "c.drug", qol = "0.9")
##' tree$AddChild("untreated", p = "1-p.treat", cost = "0", qol = "0.7")
##' tree$Set(p = "1", cost = "0", qol = "0", filterFun = data.tree::isRoot)
##' runningprobs(tree)
##' print(tree, "p", "runningprob")
##' @author Pete Dodd
##' @export
runningprobs <- function(tree) {
  tree$runningprob <- "1"
  nk <- length(tree$children)
  if (nk > 0) {
    for (i in 1:nk) {
      runningprobs0(tree$children[[i]], 1)
    }
  }
}
