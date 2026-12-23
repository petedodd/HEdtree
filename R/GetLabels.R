##' Labelling utilities
##'
##' These are two labelling functions to label edges
##' and nodes used by \code{plotter}.
##'
##' @template args-node
##' @param varz names of the node attributes to include
##' @return \code{string} to be used as label
##' @author Pete Dodd
##' @keywords internal
GetNodeLabel <- function(node, varz = c("name", "cost", "qol")) {
  nmz <- c()
  for (nm in varz) nmz <- c(nmz, node[[nm]])
  paste0(nmz, collapse = "\n")
}

#'
GetEdgeLabel <- function(node, var = "p") node[[var]]
