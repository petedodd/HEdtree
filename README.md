
<!-- README.md is generated from README.Rmd. Please edit that file -->

# HEdtree <img src='man/figures/hexbadge.png' style="float:right; height:200px;">

<!-- badges: start -->

[![R-CMD-check](https://github.com/petedodd/HEdtree/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/petedodd/HEdtree/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

HEdtree is for specifying and calculating with decision tree models,
particularly in health economics. It uses the tree objects of the
[data.tree](https://cran.r-project.org/package=data.tree) package. A
tree is labelled with probabilities and with quantities such as costs,
which can be the names of parameters or calculations using them. HEdtree
turns this into functions that calculate mean outcomes for each row of a
data set of parameters, as needed for probabilistic sensitivity
analysis.

There are also utilities to:

- read trees from text files, including lists copied from Microsoft Word
  SmartArt (`txt2tree`) and Emacs org-mode files (`org2tree`)
- combine, prune, label and plot trees (`MergeByName`, `PruneByOutcome`,
  `LabelFromData`, `plotter`)
- read a table of parameter distributions and sample from it
  (`parse.parmtable`, `makePSA`)

## Installation

You can install the development version of HEdtree from GitHub with:

``` r
# install.packages("remotes")
remotes::install_github("petedodd/HEdtree")
```

## Example

``` r
library(HEdtree)
#> 
#> Attaching package: 'HEdtree'
#> The following object is masked from 'package:stats':
#> 
#>     simulate

## a tree comparing treated and untreated patients
tree <- data.tree::Node$new("start", p = "1", cost = "0", qol = "0")
tree$AddChild("treated", p = "p.treat", cost = "c.drug", qol = "0.9")
tree$AddChild("untreated", p = "1-p.treat", cost = "0", qol = "0.7")
print(tree, "p", "cost", "qol")
#>       levelName         p   cost qol
#> 1 start                 1      0   0
#> 2  ¦--treated     p.treat c.drug 0.9
#> 3  °--untreated 1-p.treat      0 0.7

## functions for the mean cost and quality of life
funs <- makeTfuns(tree)

## apply to data with a row for each set of parameters
dat <- data.frame(p.treat = c(0.2, 0.8), c.drug = c(10, 12))
appendResults(dat, funs, verbose = FALSE)
#>   p.treat c.drug cost  qol
#> 1     0.2     10  2.0 0.74
#> 2     0.8     12  9.6 0.86
```

See `vignette("HEdtree")` for more.
