##' Get parameters for a log-normal distribution
##'
##' Parameters for a lognormal distribution: mu & sdlog from median/mean and variance
##'
##' @param mid the midpoint of the distribution (median/mean depending on \code{med})
##' @param var the variance of the distribution
##' @param med logical to assume \code{mid} is median (default) or otherwise mean.
##' @return \code{list} mu, sig being mu and sdlog for lognormal distribution
##' @examples
##' parms <- getLNparms(mid = 2, var = 0.5)
##' parms
##' qlnorm(0.5, parms$mu, parms$sig)
##' @author Pete Dodd
##' @export
getLNparms <- function(mid, var, med = TRUE) {
  if (med) {
    mu <- log(mid) # mid as median
    x <- (1 + sqrt(1 + 4 * var / mid^2)) / 2
    ans <- list(mu = mu, sig = sqrt(log(x)))
  } else {
    s2 <- log(1 + var / mid^2)
    mu <- log(mid) - s2 / 2
    ans <- list(mu = mu, sig = sqrt(s2))
  }
  ans
}

##' Get parameters for a beta distribution
##'
##' Parameters for a beta distribution: a & b from the mean and variance
##'
##' @param E Mean
##' @param V Variance
##' @return \code{list} containing a & b
##' @examples
##' parms <- getAB(E = 0.6, V = 0.02)
##' parms
##' parms$a / (parms$a + parms$b)
##' @author Pete Dodd
##' @export
getAB <- function(E, V) {
  sz <- E * (1 - E) / V - 1
  a <- sz * E
  b <- sz * (1 - E)
  list(a = a, b = b)
}

##' Utility function to remove spaces
##'
##' @param x character vector
##' @return \code{x} with all spaces removed
##' @examples
##' trm(" a b ")
##' @author Pete Dodd
##' @export
trm <- function(x) gsub(" ", "", x)

##' Utility function for extracting midpoint from bracketed uncertainty ranges
##'
##' Expects something like M (Mlo,Mhi) or M (Mlo - Mhi). The numbers can be
##' negative.
##' @param x character vector
##' @return numeric vector
##' @examples
##' midpnt(c("0.6 (0.3,0.9)", "12 (3 - 20)"))
##' @author Pete Dodd
##' @export
midpnt <- function(x) {
  x <- gsub("(.?)\\(.*", "\\1", x, perl = TRUE)
  as.numeric(trm(x))
}

## Internal: get one end of a bracketed range
## part is which end to take: "\\1" for low, "\\2" for high
## other is the pattern to use for text that is not simply two numbers in brackets
.rangepnt <- function(x, part, other) {
  x <- trm(x)
  number <- "([-+]?(?:[0-9]+\\.?[0-9]*|\\.[0-9]+)(?:[eE][-+]?[0-9]+)?)"
  range <- paste0(".*\\(", number, "[,|-]", number, "\\).*")
  simple <- grepl(range, x, perl = TRUE)
  x[simple] <- sub(range, part, x[simple], perl = TRUE)
  x[!simple] <- gsub(other, "\\1", x[!simple], perl = TRUE)
  as.numeric(x)
}

##' Utility function for extracting low point from bracketed uncertainty ranges
##'
##' Expects something like M (Mlo,Mhi) or M (Mlo - Mhi). The numbers can be
##' negative.
##' @param x character vector
##' @return numeric vector
##' @examples
##' lopnt(c("0.6 (0.3,0.9)", "12 (3 - 20)"))
##' @author Pete Dodd
##' @export
lopnt <- function(x) {
  .rangepnt(x, "\\1", ".*\\((.*?)[,|-].*")
}

##' Utility function for extracting high point from bracketed uncertainty ranges
##'
##' Expects something like M (Mlo,Mhi) or M (Mlo - Mhi). The numbers can be
##' negative.
##' @param x character vector
##' @return numeric vector
##' @examples
##' hipnt(c("0.6 (0.3,0.9)", "12 (3 - 20)"))
##' @author Pete Dodd
##' @export
hipnt <- function(x) {
  .rangepnt(x, "\\2", ".*[,|-](.*?)\\).*")
}

##' Logit function
##'
##' @param x numeric vector of probabilities
##' @return numeric vector, the log-odds of \code{x}
##' @examples
##' logit(c(0.1, 0.5))
##' @author Pete Dodd
##' @export
logit <- function(x) log(x / (1 - x))

##' Inverse logit function
##'
##' @param x numeric vector
##' @return numeric vector of probabilities
##' @examples
##' ilogit(c(-1, 0, 1))
##' @author Pete Dodd
##' @export
ilogit <- function(x) exp(x) / (1 + exp(x))


## ======== tree manipulation utility functions ========

##' Merge a tree onto another by node name
##'
##' The children of \code{nodetoadd} are copied onto every node of the tree
##' \code{rootnode} that is called \code{nodename}.
##'
##' @param rootnode Root node of the tree to add to
##' @param nodetoadd Root node of the tree whose children are added
##' @param nodename Name of the nodes to add to
##' @param usecase Match upper and lower case in \code{nodename}? If \code{FALSE},
##'  names that differ only in case are also matched.
##' @param leavesonly Merge only onto leaves? Logical
##' @return Used for its side effect of changing \code{rootnode}
##' @examples
##' tree <- txt2tree(system.file("Dx.txt", package = "HEdtree"))
##' outcome <- data.tree::Node$new("outcome")
##' outcome$AddChild("Dies", p = "cfr")
##' outcome$AddChild("Survives", p = "1-cfr")
##' MergeByName(tree, outcome, "Negative")
##' print(tree, "p")
##' @author Pete Dodd
##' @export
MergeByName <- function(rootnode,
                        nodetoadd,
                        nodename,
                        usecase = TRUE,
                        leavesonly = FALSE) {
  matches <- function(x) {
    if (usecase) x$name == nodename else tolower(x$name) == tolower(nodename)
  }
  if (!leavesonly) {
    rootnode$Do(
      function(node) {
        for (K in nodetoadd$children) node$AddChildNode(data.tree::Clone(K))
      },
      filterFun = matches
    )
  } else {
    rootnode$Do(
      function(node) {
        for (K in nodetoadd$children) node$AddChildNode(data.tree::Clone(K))
      },
      filterFun = function(x) matches(x) && x$isLeaf
    )
  }
  ## by side-effect
}

##' Ditch the top of tree on reading
##'
##' @param x Tree
##' @return The first child of \code{x}, as a tree
##' @examples
##' tree <- MSorg2tree(system.file("Dx.txt", package = "HEdtree"))
##' tree
##' top(tree)
##' @author Pete Dodd
##' @export
top <- function(x) x$children[[1]]

##' Save a plot of a tree to file
##'
##' This needs the \pkg{DiagrammeRsvg} and \pkg{rsvg} packages to be installed.
##'
##' @param tree tree to plot
##' @param fn file name, with an ending of png, pdf, svg or ps
##' @return Used for its side effect of writing the file \code{fn}
##' @examples
##' if (requireNamespace("DiagrammeRsvg", quietly = TRUE) &&
##'   requireNamespace("rsvg", quietly = TRUE)) {
##'   tree <- txt2tree(system.file("Dx.txt", package = "HEdtree"))
##'   fn <- tempfile(fileext = ".png")
##'   savetreeplot(tree, fn)
##'   unlink(fn)
##' }
##' @author Pete Dodd
##' @export
savetreeplot <- function(tree, fn) {
  DiagrammeR::export_graph(data.tree::ToDiagrammeRGraph(tree), file_name = fn)
}


##' Simpler text file to tree
##'
##' This reads a file with \code{\link{MSorg2tree}} and drops the extra node that
##' it leaves at the top of the tree.
##'
##' @param x Filename relative to the project directory, as found by
##'  \code{\link[here]{here}}, or a full path
##' @return A \code{data.tree} tree object
##' @examples
##' txt2tree(system.file("Dx.txt", package = "HEdtree"))
##' @author Pete Dodd
##' @export
txt2tree <- function(x) top(MSorg2tree(here::here(x)))

##' Write a CSV tree with labels
##'
##' The output can be edited and read back in as input to
##' \code{\link{LabelFromData}}.
##'
##' @param TREE the tree
##' @param filename file to write to
##' @param ... Label names to include
##' @return Used for its side effect of writing the file \code{filename}
##' @examples
##' tree <- data.tree::Node$new("start")
##' tree$AddChild("treated", p = "p.treat", cost = "c.drug", qol = "0.9")
##' tree$AddChild("untreated", p = "1-p.treat", cost = "0", qol = "0.7")
##' tree$Set(p = "1", cost = "0", qol = "0", filterFun = data.tree::isRoot)
##' fn <- tempfile(fileext = ".csv")
##' tree2file(tree, fn, "p", "cost")
##' read.csv(fn)
##' unlink(fn)
##' @author Pete Dodd
##' @export
tree2file <- function(TREE, filename, ...) {
  tmp <- data.tree::ToDataFrameTree(TREE, ...)
  tmp <- data.table::as.data.table(tmp)
  data.table::fwrite(tmp, file = filename)
}


##' Add/edit tree labels
##'
##' This function will set (add or overwrite) tree label values based on
##' a data.frame whose columns are the labels to be added.
##' The rows of the data.frame should correspond to the way the tree is structured.
##' This can be used in conjunction with \code{tree2file} by adding columns to
##' CSV output, reading them in to be used as data input to this function.
##'
##' @param tree a \code{data.tree} tree object
##' @param data a \code{data.frame} whose columns are the labels to be added
##' @return Used for its side effect of changing \code{tree}
##' @examples
##' tree <- data.tree::Node$new("start")
##' tree$AddChild("treated", p = "p.treat", cost = "c.drug", qol = "0.9")
##' tree$AddChild("untreated", p = "1-p.treat", cost = "0", qol = "0.7")
##' tree$Set(p = "1", cost = "0", qol = "0", filterFun = data.tree::isRoot)
##' LabelFromData(tree, data.frame(tests = c(1, 0, 0), deaths = c(0, 0.1, 0.3)))
##' print(tree, "p", "tests", "deaths")
##' @author Pete Dodd
##' @export
LabelFromData <- function(tree, data) {
  do.call(data.tree::Set, c(nodes = list(data.tree::Traverse(tree)), data))
}


##' Append a number of results to data
##'
##' @param D the PSA data
##' @param L a named list of functions, as made by \code{\link{makeTfuns}}
##' @param nmz Optional vector specifying a subset of the functions in \code{L} to run,
##'  named without the \code{fun} ending
##' @param verbose Print what's happening (default=\code{TRUE})
##' @return \code{D} with a column of results added for each function
##' @examples
##' tree <- data.tree::Node$new("start")
##' tree$AddChild("treated", p = "p.treat", cost = "c.drug", qol = "0.9")
##' tree$AddChild("untreated", p = "1-p.treat", cost = "0", qol = "0.7")
##' tree$Set(p = "1", cost = "0", qol = "0", filterFun = data.tree::isRoot)
##' dat <- data.frame(p.treat = c(0.2, 0.8), c.drug = 10)
##' appendResults(dat, makeTfuns(tree), verbose = FALSE)
##' @author Pete Dodd
##' @export
appendResults <- function(D, L, nmz = NULL, verbose = TRUE) {
  ## if not using nmz to specify
  if (is.null(nmz)) {
    nmz <- names(L)
    nmz <- gsub("fun$", "", names(L))
    nmz <- nmz[nmz != "p"] # remove p if there
  }
  ## loop
  for (nm in nmz) {
    if (verbose) cat("Calculating answers for: ", nm, "\n")
    fnm <- paste0(nm, "fun")
    D[[nm]] <- L[[fnm]](D)
  }
  if (verbose) cat("Done!\n")
  D
}
