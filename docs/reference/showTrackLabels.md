# Hide or show igv track labels

Hide or show igv track labels

## Usage

``` r
# S4 method for class 'igvR'
showTrackLabels(session, id, newState)
```

## Arguments

- session:

  An object of class igvR (the generic, shared with igvShiny, names its
  first argument `session`)

- id:

  the state when given positionally, `showTrackLabels(igv, FALSE)`;
  leave it out when passing `newState = `

- newState:

  logical, either TRUE or FALSE

## Value

`""`, invisibly

## Examples

``` r
if (interactive()) {
   igv <- igvR()
   setGenome(igv, "hg38")
   showTrackLabels(igv, FALSE)
   showTrackLabels(igv, TRUE)
}
```
