# Make a new CER trial design

Returns an object of class `cer_design`. This can be used for clinical
trials with potential adaptations that are controlled for using the
conditional error method.

## Usage

``` r
cer_design(
  weights = NULL,
  transitions = NULL,
  graph = NULL,
  alpha = double(),
  correlation = NA,
  t = 1/2,
  alpha_spending = 0,
  seq_bonf = TRUE,
  names = NULL
)
```

## Arguments

- weights:

  List of weights, measuring how important each hypothesis is

- transitions:

  Transition matrix describing the graph for the closed test procedure
  to test the hypotheses

- graph:

  Instead of weights and transitions, provide a
  [gMCPLite](https://merck.github.io/gMCPLite/reference/gMCPLite-package.html)
  or
  [graphicalMCP](https://openpharma.github.io/graphicalMCP/reference/graphicalMCP-package.html)
  graph object to define the testing procedure

- alpha:

  Single number, measuring what total alpha should be spent on the FWER

- correlation:

  Correlation matrix describing the structure of the correlations
  between the different hypotheses, use NA for uncorrelated

- t:

  numeric between 0 and 1 specifing the planned time fraction for the
  interim test

- alpha_spending:

  either alpha spending function, taking parameters alpha (for overall
  spent alpha) and t (information fraction at interim test), or the
  amount of alpha to spend at interim as a double

- seq_bonf:

  to automatically reject hypotheses at the second stage if the sum of
  their PCER is greater 1

- names:

  optional names for the hypotheses

  If no names are provided in the `names` argument, the names of the
  `weights` arguments are used. If that is also unnamed, the names `H1`,
  `H2`, etc. are used.

  If `weights`, `transitions`, or `correlation` are named (via
  [`names()`](https://rdrr.io/r/base/names.html) for vectors or
  [`rownames()`](https://rdrr.io/r/base/colnames.html)/[`colnames()`](https://rdrr.io/r/base/colnames.html)
  for matrices), they are automatically reordered to match the canonical
  hypothesis order determined as described above. An error is raised if
  the names do not match the expected hypothesis names.

## Value

An object of class `cer_design`

## Examples

``` r
as <- function(x,t) 2-2*pnorm(qnorm(1-x/2)/sqrt(t))
design <- cer_design(
 correlation=rbind(H1=c(1, NA),
                   H2=c(NA, 1)),
 weights=c(2/3, 1/3),
 alpha=0.05,
 transitions=rbind(c(0, 1),
              c(1, 0)),
 alpha_spending=as,
 t=0.5)

design
#> 
#> ── CER Design ──────────────────────────────────────────────────────────────────
#> Testing the 2 hypotheses H1 and H2 at FWER 0.05.
#> 
#> ── No interim test performed ──
#> 
#> ── No adaptations performed ──
#> 
#> ── No final test performed ──
#> 
```
