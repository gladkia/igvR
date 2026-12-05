# Set the browser window (page) title

On the default BrowserViz transport this is the inherited BrowserViz
method, unchanged. On the widget transport
(`options(igvR.transport = "widget")`) the shim sets the page's
`document.title`.

## Usage

``` r
# S4 method for class 'igvR'
setBrowserWindowTitle(obj, newTitle)
```

## Arguments

- obj:

  An object of class igvR

- newTitle:

  character string, the new window title

## Value

An empty string (invisible), the browser's reply
