##' Reading a parameter table and making utility functions
##'
##' This function is designed to simplify the workflow by allowing specification
##' of parameters/priors in an external CSV file following certain conventions.
##'
##' @details
##' The following distributions are handled:
##'
##' \describe{
##'  \item{Normal}{defined as \code{N(mean,sd)}}
##'  \item{Log-Normal}{defined as \code{LN(mu,sdlog)}}
##'  \item{Beta}{defined as \code{B(a,b)}}
##'  \item{Gamma}{defined as \code{G(shape,scale)}}
##'  \item{Exponential}{defined as \code{E(rate)}}
##'  \item{Multivariate normal}{defined over two rows, with names ending in
##'   \code{:mn} and \code{:sg}, as \code{MVN:[m1,m2]} for the means and
##'   \code{MVN:[[v1,c],[c,v2]]} for the variance-covariance matrix}
##' }
##'
##' A definition that is a single number gives a fixed parameter.
##'
##' If \code{testdir} is given, a density plot for each parameter and a table of
##' quantiles are written there. Nothing is written otherwise.
##'
##' @param data input \code{data.frame} (or similar): first column parameter name, second
##'  column definition. Any other columns are ignored.
##' @param outfile optional file name for the table of quantiles (default
##'  \code{out_parmtable.csv} in \code{testdir})
##' @param dpl number of decimal places in the table of quantiles
##' @param testdir optional directory for test output, created if needed
##' @param qn upper quantile to report in the table; the lower is \code{1-qn}
##' @param tgphfmt test graph format (default 'png', otherwise 'pdf')
##' @return A named \code{list} with an element for each parameter. For a
##'  distribution this is a list containing functions \code{r} (random draws),
##'  \code{d} (density) and \code{q} (quantiles), and the definition; for a fixed
##'  parameter it is the value.
##' @examples
##' tst <- parse.parmtable(data.frame(
##'   parm = c("blah", "nla", "fixed"),
##'   dist = c("LN(2,3)", "N(2,3)", "10")
##' ))
##' tst[[1]]$r(10)
##' tst[["blah"]]$q(0.5)
##' tst$fixed
##'
##' @author Pete Dodd
##' @export
parse.parmtable <- function(data, # in data, first col parm name, second defn
                            outfile = NULL, # name for test table out
                            dpl = 3, # number of dps for reporting (TODO)
                            testdir = NULL, # test directory & flag TODO
                            qn = .75, # quantiles to report in table TODO
                            tgphfmt = "png") { # type of graphs to use
  ## seeking to avoid R CMD check visible bindings NOTES
  pz <- mn <- sg <- Uchol <- x <- NULL

  ## data.table and tibble inputs do not give vectors with data[, 1]
  if (is.data.frame(data)) data <- as.data.frame(data)

  ## rest
  parz <- as.character(data[, 1])
  parz <- stringr::str_squish(parz) # strip whitespace
  ds <- as.character(data[, 2])
  ds <- stringr::str_squish(ds) # strip whitespace
  ## process ds
  com <- grepl(",", ds) | grepl("E\\(", ds) # commas or single parms
  mvn <- grepl("MVN", ds) # MVN
  colons <- grepl(":", parz) # colons
  vecs <- stringr::str_count(ds, "\\[") > 0 # vectors
  mats <- stringr::str_count(ds, "\\[") > 1 # matrices
  sp <- strsplit(ds, "\\(")
  dss <- unlist(lapply(sp, FUN = function(x) x[1])) # distributions
  dp <- lapply(sp, FUN = function(x) x[2]) # parms
  dp <- unlist(lapply(dp, FUN = function(X) strsplit(X, "\\)")))
  rez <- list()
  for (i in seq_along(parz)) {
    if (com[i] && !mats[i] && !colons[i] && !vecs[i]) {
      ## TODO this could be probably simplified using lapply
      ne <- new.env() # to avoid functions associating with wrong data
      ne$parm <- parz[i]
      ne$pz <- as.numeric(unlist(strsplit(dp[i], ",")))
      ne$name <- dss[i]
      if (dss[i] == "LN") {
        ne$r <- function(n) rlnorm(n, pz[1], pz[2])
        ne$d <- function(x) dlnorm(x, pz[1], pz[2])
        ne$q <- function(x) qlnorm(x, pz[1], pz[2])
      }
      if (dss[i] == "N") {
        ne$r <- function(n) rnorm(n, pz[1], pz[2])
        ne$d <- function(x) dnorm(x, pz[1], pz[2])
        ne$q <- function(x) qnorm(x, pz[1], pz[2])
      }
      if (dss[i] == "B") {
        ne$r <- function(n) rbeta(n, pz[1], pz[2])
        ne$d <- function(x) dbeta(x, pz[1], pz[2])
        ne$q <- function(x) qbeta(x, pz[1], pz[2])
      }
      if (dss[i] == "G") {
        ne$r <- function(n) rgamma(n, shape = pz[1], scale = pz[2])
        ne$d <- function(n) dgamma(n, shape = pz[1], scale = pz[2])
        ne$q <- function(n) qgamma(n, shape = pz[1], scale = pz[2])
      }
      if (dss[i] == "E") {
        ne$r <- function(n) rexp(n, pz)
        ne$d <- function(x) dexp(x, pz)
        ne$q <- function(x) qexp(x, pz)
      }
      environment(ne$r) <- ne
      environment(ne$d) <- ne
      environment(ne$q) <- ne
      rez[[parz[i]]] <- as.list(ne) # bit more user-friendly
    } else {
      ## not just simple distribution
      pn <- as.character(parz[i])
      sn <- ""
      if (colons[i]) {
        tmp <- unlist(strsplit(pn, split = ":")) # first and second bits
        tmp <- gsub(" ", "", tmp) # ditch whitespace
        pn <- tmp[1]
        sn <- tmp[2]
        if (!pn %in% names(rez)) rez[[pn]] <- list()
      }
      if (mvn[i]) { # MVN distribution!
        ds[i] <- gsub("MVN:", "", ds[i])
      }
      if (mats[i]) { # matrix
        nr <- stringr::str_count(ds[i], "\\[") - 1 # number of rows (assume sqr!)
        ds[i] <- gsub("\\]\\s*,\\s*\\[", ",", ds[i]) # gets rid of internal "],["
        ds[i] <- gsub("\\[\\s*\\[", "matrix(c(", ds[i])
        ds[i] <- gsub(
          "\\]\\s*\\]",
          paste0("),nrow=", nr, ",ncol=", nr, ",byrow=TRUE)"), ds[i]
        )
        ds[i] <- gsub("\\]", paste0("),nrow=", nr, ",ncol=", nr, ",byrow=TRUE)"), ds[i])
        M <- eval(parse(text = ds[i]))
        if (colons[i]) { # if/else
          rez[[pn]][[sn]] <- M
        } else {
          rez[[pn]] <- M
        }
      }
      if (vecs[i] && !mats[i]) { # vector
        ds[i] <- gsub("\\[", "c(", ds[i])
        ds[i] <- gsub("\\]", ")", ds[i])
        V <- eval(parse(text = ds[i]))
        if (colons[i]) { # if/else
          rez[[pn]][[sn]] <- V
        } else {
          rez[[pn]] <- V
        }
      }
      if (mvn[i] && length(rez[[pn]]) == 2) { # MVN distribution ready
        rez[[pn]][["name"]] <- "MVN"
        rez[[pn]]$Uchol <- chol(rez[[pn]]$sg)
        rez[[pn]]$parm <- pn
        ne <- list2env(x = rez[[pn]])
        ne$r <- function(n) MASS::mvrnorm(n, mu = mn, Sigma = sg)
        ne$d <- function(x) 0
        ne$q <- function(x) {
          z <- qnorm(x)
          z <- z %*% Uchol # make these correlated normals
          z + matrix(mn, ncol = ncol(z), nrow = nrow(z), byrow = TRUE)
        }
        environment(ne$r) <- ne
        environment(ne$d) <- ne
        environment(ne$q) <- ne
        rez[[pn]] <- as.list(ne)
      }
      ## conditions for scalar
      if (!vecs[i] && !mats[i] && !mvn[i]) {
        V <- as.numeric(ds[i])
        if (colons[i]) { # if/else
          rez[[pn]][[sn]] <- V
        } else {
          rez[[pn]] <- V
        }
      }
    }
  }
  if (!is.null(testdir)) {
    if (!dir.exists(testdir)) dir.create(testdir)
    if (is.null(outfile)) outfile <- paste0(testdir, "/out_parmtable.csv")
    otbl <- list()
    ## plots
    for (i in seq_along(rez)) {
      if (is.list(rez[[i]]) && !is.null(rez[[i]]$name)) { # distributions only
        ## plots
        if (tgphfmt == "pdf") pdf(paste0(testdir, "/", rez[[i]]$parm, ".pdf"))
        if (tgphfmt == "png") png(paste0(testdir, "/", rez[[i]]$parm, ".png"))
        if (rez[[i]]$name == "LN") {
          curve(rez[[i]]$d(x),
            from = exp(rez[[i]]$pz[1] - 3 * rez[[i]]$pz[2]),
            to = exp(rez[[i]]$pz[1] + 3 * rez[[i]]$pz[2]), n = 200
          )
        }
        if (rez[[i]]$name == "N") {
          curve(rez[[i]]$d(x),
            from = (rez[[i]]$pz[1] - 3 * rez[[i]]$pz[2]),
            to = (rez[[i]]$pz[1] + 3 * rez[[i]]$pz[2]), n = 200
          )
        }
        if (rez[[i]]$name == "B") {
          curve(rez[[i]]$d(x), from = 0, to = 1, n = 200)
        }
        if (rez[[i]]$name == "G") {
          curve(rez[[i]]$d(x), from = 0, to = prod(rez[[i]]$pz) * 3, n = 200)
        }
        if (rez[[i]]$name == "E") {
          curve(rez[[i]]$d(x), from = 0, to = 5 / rez[[i]]$pz, n = 200)
        }
        if (rez[[i]]$name == "MVN") {
          plot(rez[[i]]$r(1e3))
        }
        title(rez[[i]]$parm)
        dev.off()
        ## quantiles
        if (rez[[i]]$name != "MVN") {
          otbl[[rez[[i]]$parm]] <- data.frame(
            parm = rez[[i]]$parm, mid = rez[[i]]$q(.5),
            lo = rez[[i]]$q(1 - qn), hi = rez[[i]]$q(qn)
          )
        }
      }
    }
    if (length(otbl) > 0) {
      otbl <- do.call("rbind", otbl)
    } else { # nothing to summarize: table with no rows
      otbl <- data.frame(parm = character(), mid = numeric(), lo = numeric(), hi = numeric())
    }
    fmt <- paste0("%.", dpl, "f")
    otbl$mid <- sprintf(fmt, as.numeric(otbl$mid))
    otbl$hi <- sprintf(fmt, as.numeric(otbl$hi))
    otbl$lo <- sprintf(fmt, as.numeric(otbl$lo))
    otbl$qrng <- paste0("(", otbl$lo, " - ", otbl$hi, ")", recycle0 = TRUE)
    otbl$mqrng <- paste0(otbl$mid, " ", otbl$qrng, recycle0 = TRUE)
    write.csv(otbl, file = outfile, row.names = FALSE)
  }
  rez
}
