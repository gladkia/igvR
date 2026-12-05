# Close the igvR browser connection

On the default BrowserViz transport this is the inherited BrowserViz
method, unchanged. On the widget transport
(`options(igvR.transport = "widget")`) it stops the httpuv server,
closes the WebSocket and removes the object's site and tracks
directories. Calling it again is a no-op.

## Usage

``` r
# S4 method for class 'igvR'
closeWebSocket(obj)
```

## Arguments

- obj:

  An object of class igvR

## Value

The igvR object (invisible)
