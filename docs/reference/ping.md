# Test the connection between your R session and the webapp

Test the connection between your R session and the webapp

## Usage

``` r
# S4 method for class 'igvR'
ping(obj, msecDelay = 0)
```

## Arguments

- obj:

  An object of class igvR

- msecDelay:

  don't return until these many milliseconds have passed, default 0

## Value

"pong"

## Details

On the widget transport (`options(igvR.transport = "widget")`) the shim
in the page answers the ping; the reply arrives as a WebSocket input and
the wait is bounded by `getOption("igvR.timeout", 30)`.

## Examples

``` r
if (interactive()) {
   igv <- igvR()
   ping(igv)
   }
```
