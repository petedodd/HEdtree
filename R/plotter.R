##' A plotter for decision tree models
##'
##' This is a simplified plotting utility that allows visual checking of decision
##' tree models. By default, the node names, costs, HRQoLs are displayed as well
##' as the edge probabilities. The node attributes to display can be specified in
##' `varz`. The boolean `edgelabel` variable allows turning the edge labels off.
##'
##' @template args-node
##' @param varz names of the node attributes to show in the boxes
##' @param edgelabel whether to show probabilities on the edges
##' @return \code{DiagrammeR} object
##' @examples
##' tree <- data.tree::Node$new("start")
##' tree$AddChild("treated", p = "p.treat", cost = "c.drug", qol = "0.9")
##' tree$AddChild("untreated", p = "1-p.treat", cost = "0", qol = "0.7")
##' tree$Set(p = "1", cost = "0", qol = "0", filterFun = data.tree::isRoot)
##' plotter(tree)
##' plotter(tree, varz = "name", edgelabel = FALSE)
##' @author Pete Dodd
##' @importFrom grDevices dev.off pdf png
##' @importFrom graphics curve title
##' @importFrom stats dbeta dexp dgamma dlnorm dnorm
##'             qbeta qexp qgamma qlnorm qnorm rbeta
##'             rexp rgamma rlnorm rmultinom rnorm runif
##' @importFrom utils write.csv
##' @md
##' @export
plotter <- function(node, varz = c("name", "cost", "qol"), edgelabel = TRUE) {
  nodelab <- function(x) GetNodeLabel(x, varz = varz)

  if (edgelabel) {
    data.tree::SetEdgeStyle(node, fontname = "helvetica", label = GetEdgeLabel)
  } else {
    data.tree::SetEdgeStyle(node, fontname = "helvetica", label = "")
  }
  data.tree::SetNodeStyle(node, fontname = "helvetica", label = nodelab, shape = "box")
  data.tree::SetGraphStyle(node, rankdir = "LR")
  plot(node)
}
