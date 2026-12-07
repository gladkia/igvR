# Print a short summary of an igvR object

Prints the transport state: not started, open (with its port) or closed.
The page URL is not printed: it carries the session token.

## Usage

``` r
# S4 method for class 'igvR'
show(object)
```

## Arguments

- object:

  An object of class igvR

## Value

`NULL` (invisible), called for the printed summary

## Examples

``` r
show(methods::new("igvR"))
#> igvR object (igvShiny widget), not started
```
