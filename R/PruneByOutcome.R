##' Utility to subset trees by leaf outcome
##'
##' The purpose of this utility is to allow calculation of tree averages
##' conditional on a specified outcome. This has particular usefulness if a tree
##' is to calculate transitions for use in with other models (e.g. ODEs or
##' Markov models)
##'
##' @title Prune Trees by Outcome
##' @param TREE an input tree
##' @param outcome a string for a variable that can be interpreted as >0 on positive outcome leaves.
##'  Every leaf needs a value; other nodes do not.
##' @param negate whether the indicator should be negated
##' @return a pruned tree only containing routes to leaves with positive outcomes
##' @examples
##' tree <- data.tree::Node$new("start")
##' tree$AddChild("treated", p = "p.treat", cost = "c.drug", qol = "0.9")
##' tree$AddChild("untreated", p = "1-p.treat", cost = "0", qol = "0.7")
##' tree$Set(p = "1", cost = "0", qol = "0", filterFun = data.tree::isRoot)
##' tree$Set(alive = c(0, 1, 0))
##' PruneByOutcome(tree, "alive")
##' PruneByOutcome(tree, "alive", negate = TRUE)
##' @author Pete Dodd
##' @import data.tree
##' @export
PruneByOutcome <- function(TREE, outcome, negate = FALSE) {
  newtree <- data.tree::Clone(TREE)
  ## outcomes are only needed on the leaves
  value <- function(x) suppressWarnings(as.numeric(x[[outcome]]))
  leaves <- data.tree::Traverse(newtree, filterFun = data.tree::isLeaf)
  bad <- Filter(function(x) length(value(x)) != 1 || is.na(value(x)), leaves)
  if (length(bad) > 0) {
    stop(
      "No numeric value of '", outcome, "' for leaves: ",
      paste(vapply(bad, function(x) x$pathString, ""), collapse = ", ")
    )
  }
  newtree$Set(anyout = 0)
  newtree$Set(
    anyout = 1,
    filterFun = function(x) length(x$children) == 0 && (value(x) > 0) != negate
  )
  newtree$Do(function(x) x$anyout <- data.tree::Aggregate(x, "anyout", sum), traversal = "post-order")
  data.tree::Prune(newtree, function(x) x$anyout > 0) # removes all subtrees with anyout==0
  newtree$Do(function(node) node$RemoveAttribute("anyout"))
  newtree
}
