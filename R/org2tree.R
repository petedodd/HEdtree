##' Utility function for \code{org2LoL}
##'
##' This does the work underlying \code{org2LoL} and \code{org2tree}.
##' The function recursively evaluates to parse Emacs org-mode files.
##'
##' @param inp character vector of node names, in the order of the file
##' @param lvl the level to start from
##' @param LVLS numeric vector of the levels of each element of \code{inp}
##' @return A \code{list} of \code{list}s
##' @examples
##' str(orgAns0(c("Test", "Positive", "Treated", "Negative"), 1, c(1, 2, 3, 2)))
##' @author Pete Dodd
##' @export
orgAns0 <- function(inp, lvl, LVLS) {
  tpz <- which(LVLS == lvl)
  ans <- list()
  if (length(tpz) > 0) {
    for (i in seq_along(tpz)) {
      st <- tpz[i]
      if (i < length(tpz)) {
        nd <- tpz[i + 1]
      } else {
        nd <- length(inp)
      }
      ans[[inp[st]]] <- orgAns0(inp[st:nd], lvl + 1, LVLS[st:nd])
    }
  }
  ans
}


##' Emacs org-mode file to list-of-lists
##'
##' Reads an Emacs org-mode file and generates a list-of-lists.
##' This is used primarily as an intermediate: \code{org2tree}
##' returns a \code{data.tree} directly.
##'
##' @param fn the filename
##' @return A \code{list} of \code{list}s
##' @examples
##' fn <- tempfile(fileext = ".org")
##' writeLines(c("* Test", "** Positive", "*** Treated", "** Negative"), fn)
##' str(org2LoL(fn))
##' unlink(fn)
##' @author Pete Dodd
##' @export
org2LoL <- function(fn) {
  ## get text
  con <- file(fn)
  txt <- readLines(con)
  close(con)
  ## restrict to org bullets
  bulz <- grepl("^\\*+\\s", txt)
  txt <- txt[bulz]
  lvls <- as.numeric(regexpr("\\s", txt)) - 1 # get level of bullet
  txt <- gsub("^\\*+\\s", "", txt) # strip stars
  txt <- gsub("^\\s+|\\s+$", "", txt) # strip leading/trailing space
  orgAns0(txt, 1, lvls)
}


##' Emacs org-mode file to \code{data.tree} tree
##'
##' Reads an Emacs org-mode file and generates a \code{data.tree} tree object.
##' This enables rapid specification of and experimentation with tree logics.
##' Different levels of the hierarchy as specified by the number of asterisks
##' the line begins with (a space must follow the asterisks).
##' Emacs provides folding and other tools for rapidly editing org-mode files.
##'
##' @param fn the filename
##' @return A \code{data.tree} tree object
##' @examples
##' fn <- tempfile(fileext = ".org")
##' writeLines(c("* Test", "** Positive", "*** Treated", "** Negative"), fn)
##' org2tree(fn)
##' unlink(fn)
##' @author Pete Dodd
##' @export
org2tree <- function(fn) {
  top(data.tree::as.Node(org2LoL(fn = fn)))
}

##' Text file to \code{data.tree} tree
##'
##' This function reads an MS word organisation chart (saved as plain text)
##' file and generates a \code{data.tree} tree object.
##' This enables rapid specification of and experimentation with tree logics.
##' Different levels of the hierarchy are specified in the text file by the
##' number of tabs the line begins with. The result has an extra node at the top,
##' which can be removed with \code{\link{top}}; \code{\link{txt2tree}} does this.
##'
##' @param fn the filename
##' @return A \code{data.tree} tree object
##' @examples
##' MSorg2tree(system.file("Dx.txt", package = "HEdtree"))
##' @author Pete Dodd
##' @export
MSorg2tree <- function(fn) {
  txt <- readLines(fn)
  tmp <- gsub("\\t", "\\*", txt)
  tmp <- paste0("*", tmp)
  txt <- stringr::str_replace(tmp, "^(\\*+)", "\\1 ")
  ## see above
  bulz <- grepl("^\\*+\\s", txt)
  txt <- txt[bulz]
  lvls <- as.numeric(regexpr("\\s", txt)) - 1 # get level of bullet
  txt <- gsub("^\\*+\\s", "", txt) # strip stars
  txt <- gsub("^\\s+|\\s+$", "", txt) # strip leading/trailing space
  tmp <- orgAns0(txt, 1, lvls)
  data.tree::as.Node(tmp)
}
