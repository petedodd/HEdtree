##' Making Odin ODEs from tree
##'
##' This writes ordinary differential equations for flow through a tree, in the
##' syntax used by the \pkg{odin} package. The equations can be used as part of a
##' wider model, for example to put a diagnostic process in a model of disease
##' transmission.
##'
##' Each node is a compartment, with people waiting there for a mean time
##' \code{T} before moving to one of its children with probability \code{p}.
##' The compartments are named by position in the tree, e.g. \code{N1.2.1} is the
##' first child of the second child of the root. These names are added to the tree
##' as \code{oname}.
##'
##' Connecting the tree to a wider model takes two steps:
##' \itemize{
##'  \item Entry: \code{rootinflow} is the rate that people enter the tree. The
##'   same rate should be subtracted from the compartment they come from. If the
##'   root has a time \code{T} they wait there first. If this is missing or 0
##'   they go straight to the children of the root.
##'  \item Exit: people leave the tree from leaves with a time \code{T}, at the
##'   rates in \code{outrates} in the output. These should be added to the
##'   compartments they go to. Leaves with \code{T} of 0 have no exit, and so
##'   count everyone who has arrived.
##' }
##' The equations do not include any other ways of leaving, such as death while
##' waiting.
##'
##' @param tree input tree
##' @param rootname base for naming convention
##' @param rootinflow the rate that people enter the tree, as a string of odin
##'  code. Any variables in this that are not in the tree must be defined in the
##'  wider model, including array indices if needed. The default of \code{"0"}
##'  has nobody entering, and no equation for the root.
##' @param dimensions the dimensions if an array model
##' @param times.array should the timescales also be arrays or not?
##' @param quants vector of names of quantities like cost, which are accumulated
##'  each time someone enters a node
##' @return A \code{list} with elements \code{odata} (a \code{data.table} of the
##'  parts of the equations for each node), \code{pmz} (names of the parameters) and
##'  \code{EQNS} (character vector of odin code)
##' @examples
##' ## people with symptoms wait to be tested, then wait for treatment
##' tree <- data.tree::Node$new("Presents", p = "1", T = "t.present")
##' tree$AddChild("Treated", p = "p.pos", T = "t.treat")
##' tree$AddChild("Missed", p = "1-p.pos", T = "t.miss")
##'
##' ## they enter the tree from compartment I of a wider model
##' model <- makeOdinModel(tree, rootinflow = "care*I")
##' cat(model$EQNS, sep = "\n")
##'
##' ## rates of leaving, for adding to the wider model
##' out <- model$odata$outrates
##' names(out) <- model$odata$oname
##' id <- tree$Get("oname")
##' wider <- c(
##'   paste("deriv(I) <- -care*I +", out[id["Missed"]]),
##'   paste("deriv(R) <-", out[id["Treated"]])
##' )
##' cat(wider, sep = "\n")
##' @author Pete Dodd
##' @export
makeOdinModel <- function(tree,
                          rootname = "N1", # naming convention
                          rootinflow = "0", # specify a root inflow
                          dimensions = c(), # dimensions of arrays
                          times.array = FALSE, # are times arrays as well?
                          quants = c()) { # rates to compute
  ## setup to avoid no visible bindings NOTES on R CMD check
  bname <- from <- oname <- p <- op <- oT <- NULL
  inrates <- inits <- onameto <- outrates <- NULL
  dyx <- quantsL <- qn <- .SD <- NULL

  ## add aliased names: should work by side-effect on tree
  tree$Set(oname = rootname)
  tree$Do(function(node) {
    if (!node$isLeaf) {
      for (i in 1:node$count) {
        node$children[[i]]$oname <- paste(node$oname, i, sep = ".")
      }
    }
  })

  ## dimension prep stuff
  L <- length(dimensions)
  brkts <- fbrkts <- ""
  if (L > 0) {
    inmz <- c("i", "j", "k", paste0("i", 1:5)) # TODO check
    ## bits for empty brackets
    if (L > 1) {
      brkts <- rep(",", L - 1)
    }
    brkts <- paste(brkts, collapse = "")
    brkts <- paste0("[", brkts, "]")
    ## bits for full brackets
    fbrkts <- inmz[1:L]
    fbrkts <- paste(fbrkts, collapse = ",")
    fbrkts <- paste0("[", fbrkts, "]")
    ## dimension bits
    dmz <- paste(dimensions, collapse = ",")
    dmz <- paste0("c(", dmz, ")")
  }

  ## grab parameters
  tmp <- showParmz(tree, parmz = c("p", "T"))
  pmz <- .labelvars(c(tmp$vars, tmp$calcs))

  ## extract relevant structure
  ## NOTE T below is a column of DF (times), not TRUE
  DF <- data.table::as.data.table(data.tree::ToDataFrameNetwork(tree$root, "p", "T", "oname"))
  if (length(quants) > 0) {
    for (qn in quants) {
      tmp <- data.table::as.data.table(data.tree::ToDataFrameNetwork(tree$root, "oname", qn))
      bname <- c("oname", qn)
      tmp <- tmp[, bname, with = FALSE]
      DF <- merge(DF, tmp, by = "oname")
    }
  }
  ## the root is not in DF: if it has a time, add it so that it gets an equation
  inflow <- as.character(rootinflow)
  if (grepl("[-+]", inflow)) inflow <- paste0("(", inflow, ")")
  rootT <- as.character(tree$T)
  rootwaits <- length(rootT) == 1 && !is.na(rootT) && rootT != "0"
  if (inflow != "0" && rootwaits) {
    label <- function(a) if (is.null(tree[[a]])) NA_character_ else as.character(tree[[a]])
    rootrow <- lapply(names(DF), label)
    names(rootrow) <- names(DF)
    rootrow$from <- NA_character_
    rootrow$to <- tree$name
    DF <- DF[, lapply(.SD, as.character)]
    DF <- rbind(DF, data.table::as.data.table(rootrow))
  }
  tnmz <- .labelvars(DF$T) # time names
  ntnmz <- setdiff(pmz, tnmz) # not time names
  hsh <- DF[, list(from, oname, op = p, oT = T)] # nolint: T_and_F_symbol_linter.
  DF <- merge(DF,
    hsh[, list(to = from, onameto = oname, op, oT)],
    by = "to", all.x = TRUE
  )
  ## parameters that are arrays need brackets
  arrays <- if (times.array) c(ntnmz, tnmz) else ntnmz
  DF[, op := .addbrackets(op, arrays, fbrkts)]
  DF[, T := .addbrackets(T, arrays, fbrkts)] # nolint: T_and_F_symbol_linter.
  ## in rate strings
  DF[, inrates := paste0(oname, fbrkts, "*(", op, ")/(", T, ")")] # nolint: T_and_F_symbol_linter.

  ## make in rates in right place and initial
  DFU <- unique(DF[, list(oname)])
  DFU[, inits := paste0("initial(", oname, brkts, ") <- 0")]
  DFU <- merge(DFU, DF[T != 0, list(oname = onameto, inrates)], # nolint: T_and_F_symbol_linter.
    by = "oname", all.x = TRUE
  )
  DFU[is.na(inrates), inrates := "0"]
  inflow <- .addbrackets(inflow, arrays, fbrkts)
  DFU[oname == rootname, inrates := inflow]
  if (inflow != "0" && !rootwaits) { # no time at root: straight to its children
    for (kid in tree$children) {
      kidname <- kid$oname
      kidp <- .addbrackets(kid$p, arrays, fbrkts)
      DFU[oname == kidname, inrates := paste0(inflow, "*(", kidp, ")")]
    }
  }

  ## make outrates
  DF[, outrates := paste0(oname, fbrkts, "/(", T, ")")] # nolint: T_and_F_symbol_linter.
  DFU <- merge(DFU, unique(DF[T != 0, list(oname, outrates)]), # nolint: T_and_F_symbol_linter.
    by = "oname", all.x = TRUE
  )
  DFU[is.na(outrates), outrates := "0"]


  ## finalize dynamics
  DFU[, dyx := paste0("deriv(", oname, brkts, ") <- ", inrates, " - ", outrates)]

  ## keep the tree path/names
  DFU <- merge(DFU, hsh[, list(oname, from)], by = "oname", all.x = TRUE)

  ## dimz bit
  dmzbit <- NULL
  if (L > 0) {
    ## parameters
    for (pn in ntnmz) {
      tmp <- paste0("dim(", pn, ") <- ", dmz)
      dmzbit <- c(dmzbit, tmp)
    }
    if (times.array) {
      for (pn in tnmz) {
        tmp <- paste0("dim(", pn, ") <- ", dmz)
        dmzbit <- c(dmzbit, tmp)
      }
    }
    ## variables
    for (vn in DFU[, unique(oname)]) {
      tmp <- paste0("dim(", vn, ") <- ", dmz)
      dmzbit <- c(dmzbit, tmp)
    }
  }

  ## input bit
  imp1 <- paste0(ntnmz, brkts, " <- user()", recycle0 = TRUE)
  if (times.array) {
    imp2 <- paste0(tnmz, brkts, " <- user()", recycle0 = TRUE)
  } else {
    imp2 <- paste0(tnmz, " <- user()", recycle0 = TRUE)
  }
  imp <- c(imp1, imp2)

  ## quantities calculator
  ## NOTE also needs to be array
  qntz <- NULL
  declared <- pmz
  if (length(quants) > 0) {
    quantsL <- c("oname", quants)
    DFU <- merge(DFU,
      unique(DF[, quantsL, with = FALSE]), # DF repeats nodes with several children
      by = "oname"
    )
    for (qn in quants) {
      labels <- as.character(DFU[[qn]])
      labels[is.na(labels)] <- "0" # as in getAQ
      qnmz <- setdiff(.labelvars(labels), declared) # still to declare
      declared <- c(declared, qnmz)
      tmp1 <- NULL
      tmp2 <- paste0("initial(", qn, brkts, ") <- 0")
      tmp3a <- paste0("deriv(", qn, brkts, ") <- ")
      tmp3b <- .addbrackets(labels, arrays, fbrkts)
      sums <- grepl("[-+]", tmp3b)
      tmp3b[sums] <- paste0("(", tmp3b[sums], ")", recycle0 = TRUE)
      tmp3c <- paste0("* ", DFU[, inrates])
      tmp3 <- paste0(tmp3a, paste(tmp3b, tmp3c, collapse = "+"))
      if (L > 0) {
        tmp4 <- paste0("dim(", qn, ") <- ", dmz)
      } else {
        tmp4 <- NULL
      }
      ## declare cost vars
      if (length(qnmz) > 0) { # NOTE could introduce brackets/dims
        tmp5 <- paste0(qnmz, "<- user()")
      } else {
        tmp5 <- NULL
      }
      tmp <- c(tmp1, tmp2, tmp3, tmp4, tmp5)
      qntz <- c(qntz, tmp)
    }
  }

  ## make odin equations
  EQNS <- c(DFU$inits, DFU$dyx)
  EQNS <- c(imp, EQNS) # add in parameters
  EQNS <- c(EQNS, dmzbit) # dimension statements
  EQNS <- c(EQNS, qntz) # aux quantities

  list(odata = (DFU), pmz = pmz, EQNS = EQNS)
}

## Internal: names of the variables used in tree labels
.labelvars <- function(x) {
  x <- unique(as.character(x[!is.na(x)]))
  as.character(unique(unlist(lapply(x, function(y) all.vars(parse(text = y))))))
}

## Internal: add array brackets to the variables vars where they appear in txt
.addbrackets <- function(txt, vars, brackets) {
  txt <- as.character(txt)
  if (brackets == "") {
    return(txt)
  }
  for (v in vars) { # whole names only: names can contain dots
    txt <- gsub(paste0("(?<![\\w.])\\Q", v, "\\E(?![\\w.])"), paste0(v, brackets), txt, perl = TRUE)
  }
  txt
}
