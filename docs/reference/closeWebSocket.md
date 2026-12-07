# Close the igvR browser connection

Stops the httpuv server, closes the WebSocket and removes the object's
site and tracks directories. Calling it again is a no-op.

## Usage

``` r
closeWebSocket(obj)

# S4 method for class 'igvR'
closeWebSocket(obj)
```

## Arguments

- obj:

  An object of class igvR

## Value

The igvR object (invisible)
