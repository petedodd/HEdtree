# HEdtree 0.1.0

First version prepared for CRAN. Existing code should run unchanged, apart from the
bug fixes listed below.

* The licence is now MIT (previously CC BY 4.0).
* R 4.1 or later is needed, as was already the case for the DiagrammeR package.
* ggplot2 is no longer needed. The packages used to save plots
  (DiagrammeRsvg and rsvg) are now suggested.
* Tree strings that use functions from ggplot2, here, MASS or stringr now need
  that package to be loaded with `library()`.
* All functions have fuller help pages with examples.
* `showAllParmz()` has an argument `parmz`, as in `showParmz()`, for trees with
  quantities other than `cost` and `qol`.
* `vignette("example")` is now a complete worked example.
* Added tests.

Bug fixes, for cases that previously stopped with an error:

* `parse.parmtable()` accepts a data.table or tibble.
* `parse.parmtable()` with `testdir` works when there are no distributions to
  report, or when some parameters are vectors or matrices.
* `PruneByOutcome()` no longer needs the outcome on nodes that are not leaves,
  and names any leaves without a value.
* `makePSA()` gives clear errors when `dbls` is missing names for a pair of
  parameters, or when a parameter is a vector or matrix.

Bug fixes that change results:

* `lopnt()` and `hipnt()` read negative numbers and exponents correctly. For
  example, `hipnt("-1 (-2,-0.5)")` gave 0.5 and is now -0.5.
* `MergeByName()` with `usecase = FALSE` ignores case when matching node names.
  This argument previously had no effect.
* `makeOdinModel()` with `quants` no longer repeats the equations of nodes with
  several children, or counts their quantities more than once.
* `makeOdinModel()` works when labels are decimals or calculations, such as
  `0.5` or `c1/2`. These were declared as inputs, which is not valid odin code.
  Quantities that are sums are now put in brackets before being multiplied.
* `makeOdinModel()` now uses `rootinflow`, which previously had no effect, so that
  trees can be joined to a wider model. See `vignette("HEdtree")`.

# HEdtree 0.0.0.9000

* Added a `NEWS.md` file to track changes to the package.
