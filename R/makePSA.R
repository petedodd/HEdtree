##' Make PSA data.table from parameter object
##'
##' This function facilitates generating a PSA data.table object from a parameter object
##'
##' @param N number of samples (rows)
##' @param P parameter object (eg from parse.parmtable)
##' @param dbls list of 2-D name vectors for any parameter pairs
##'    generated jointly (same order as in \code{P}). Needed for each
##'    multivariate normal, which must have two dimensions.
##' @return \code{data.table} with a column for each parameter and \code{N} rows
##' @examples
##' parms <- parse.parmtable(data.frame(
##'   NAME = c("p.treat", "c.drug", "acc:mn", "acc:sg"),
##'   DISTRIBUTION = c("B(2,8)", "10", "MVN:[0,2]", "MVN:[[1,-0.5],[-0.5,1]]")
##' ))
##' makePSA(5, parms, dbls = list(c("logit.sens", "logit.spec")))
##' @author Pete Dodd
##' @import data.table
##' @export
makePSA <- function(N, P, dbls = list()) {
  D <- nmz <- list()
  unnamed <- c() # any pairs without names in dbls
  nd <- 1
  for (nm in names(P)) {
    if (length(P[[nm]]) > 1) {
      if (!is.list(P[[nm]])) {
        stop("Parameter '", nm, "' is a vector or matrix: only distributions and single numbers can be used.")
      }
      D[[nm]] <- data.table::data.table(P[[nm]]$r(N))
    } else { # non-random parameters
      D[[nm]] <- data.table::data.table(rep(P[[nm]], N))
    }
    if (ncol(D[[nm]]) == 2) {
      if (nd <= length(dbls)) {
        nmz[[nm]] <- colnames(D[[nm]]) <- dbls[[nd]]
        nd <- nd + 1
      } else {
        unnamed <- c(unnamed, nm)
      }
    } else {
      names(D[[nm]]) <- nm
      nmz[[nm]] <- nm
    }
  }
  if (length(unnamed) > 0 && length(nmz) > 0) {
    stop(
      "No column names for jointly generated parameters: ", paste(unnamed, collapse = ", "),
      ". Give a pair of names for each in 'dbls'."
    )
  }
  D <- data.table::setDT(unname(unlist(D, recursive = FALSE)))
  nmz <- unname(unlist(nmz))
  names(D) <- nmz
  D
}
## TODO could extend this to LHS sampling
