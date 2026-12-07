# Specify (supply) the javascript function run on track click event

Specify (supply) the javascript function run on track click event

## Usage

``` r
# S4 method for class 'igvR'
setTrackClickFunction(session, id, javascriptFunction)
```

## Arguments

- session:

  An object of class igvR (the generic, shared with igvShiny, names its
  first argument `session`)

- id:

  the function when given positionally,
  `setTrackClickFunction(igv, list(...))`; leave it out when passing
  `javascriptFunction = `. It is never used as a viewer id (an igvR
  object is bound to one viewer)

- javascriptFunction:

  NULL (back to the igv.js default popover), or a 2-element named list:
  `arguments` and `body`, each a single string (body non-empty), e.g.
  `list(arguments = "track, popoverData", body = "return '<b>' + track.name + '</b>';")`

## Value

`""`, invisibly, once the request is sent

## Details

The page compiles the function with `new Function(arguments, body)` and
calls it as `fn(track, popoverData)`. Its return value decides the
popover: `undefined` or `true` keeps the igv.js default popover, a
string becomes the popover HTML, anything else (e.g. `false`) shows no
popover. `NULL` removes the function and restores the default.

The function runs in the page with the page's privileges: its body must
come from the app author and never be built from end-user input.

## Examples

``` r
if (interactive()) {
   igv <- igvR()
   setTrackClickFunction(igv, list(arguments = "track, popoverData",
                                   body = "return '<b>' + track.name + '</b>';"))
   # back to the default popover:
   setTrackClickFunction(igv, NULL)
}
```
