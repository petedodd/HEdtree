##' List parameters in model
##'
##' This function just fetches the parameters used in the model.
##' It separates those which are basic and require separate definition from
##' those that are specified via calculations.
##'
##' @template args-node
##' @param parmz names of the node attributes to search for parameters
##' @return \code{list} of length 2: unique basic parameters (\code{vars})
##'  and unique calculation-defined parameters (\code{calcs})
##' @examples
##' tree <- data.tree::Node$new("start")
##' tree$AddChild("treated", p = "p.treat", cost = "c.drug", qol = "0.9")
##' tree$AddChild("untreated", p = "1-p.treat", cost = "0", qol = "0.7")
##' tree$Set(p = "1", cost = "0", qol = "0", filterFun = data.tree::isRoot)
##' showParmz(tree)
##' @author Pete Dodd
##' @export
showParmz <- function(node, parmz = c("cost", "p", "qol")) {
  varnmz <- c()
  for (pm in parmz) {
    varnmz <- c(varnmz, node$Get(pm))
  }
  varnmz <- varnmz[!is.na(varnmz)]
  calx <- grepl("[*|(|)|+|/|-]", varnmz) # which are calculations
  calcs <- varnmz[calx] # calculations
  varnmz <- varnmz[!calx] # atomic
  varnmz <- varnmz[varnmz != "0"]
  varnmz <- varnmz[varnmz != "1"]
  varnmz <- unique(varnmz)
  calcs <- unique(calcs)
  list(
    vars = varnmz,
    calcs = calcs
  )
}


##' List all parameters in model
##'
##' Fetches the parameters used in the model for use in testing, including those
##' that only appear within calculations.
##'
##' @param TREE decision tree object
##' @param parmz names of the node attributes to search for parameters
##' @return character vector of unique basic parameters
##' @examples
##' tree <- data.tree::Node$new("start")
##' tree$AddChild("treated", p = "p.treat", cost = "c.drug", qol = "0.9")
##' tree$AddChild("untreated", p = "1-p.treat", cost = "0", qol = "0.7")
##' tree$Set(p = "1", cost = "0", qol = "0", filterFun = data.tree::isRoot)
##' showAllParmz(tree)
##' @author Pete Dodd
##' @export
showAllParmz <- function(TREE, parmz = c("cost", "p", "qol")) {
  B <- showParmz(TREE, parmz = parmz)
  ## get calx
  cx <- B$calcs
  cx <- gsub("\\*|\\+|-|\\/|\\(|\\)", " ", cx)
  cx <- paste(cx, collapse = " ")
  cx <- strsplit(cx, split = " ")[[1]]
  cx <- cx[cx != ""]
  cx <- cx[cx != "1"]
  ## get non calcs
  cx <- c(cx, B$vars)
  unique(cx)
}

##' Make test data for a model
##'
##' This function makes a dummy PSA dataset based on a set of
##' parameters for function testing. All values are random draws between 0 and 1.
##'
##' @param ncheck number of rows to make
##' @param vnames vector of parameter names
##' @return \code{data.table} of dummy PSA for testing tree functions
##' @examples
##' tree <- data.tree::Node$new("start")
##' tree$AddChild("treated", p = "p.treat", cost = "c.drug", qol = "0.9")
##' tree$AddChild("untreated", p = "1-p.treat", cost = "0", qol = "0.7")
##' tree$Set(p = "1", cost = "0", qol = "0", filterFun = data.tree::isRoot)
##' tree$Set(check = c(0, 1, 1))
##' dat <- makeTestData(5, showAllParmz(tree))
##' dat
##' ## the probabilities leaving the tree should add up to 1
##' makeTfuns(tree, "check")$checkfun(dat)
##' @author Pete Dodd
##' @export
makeTestData <- function(ncheck, vnames) {
  A <- data.table::data.table(vnames, value = runif(length(vnames)))
  A <- A[rep(seq_along(vnames), each = ncheck)]
  idz <- rep(1:ncheck, length(vnames))
  A$id <- idz
  A$value <- runif(nrow(A))
  data.table::dcast(A, id ~ vnames,
    value.var = "value"
  )
}
## TODO document risks etc - runifs
## ensure that data.table dependency supplied
