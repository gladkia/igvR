# convert file path to URI-compatible file path

On operating systems with a file separator other than "/" (i.e.,
Windows), convert the file separator to "/" so that igv.js can extract
the file name (and infer the file format) from a data URL of the form
"http://host:port?path".

## Usage

``` r
conv_fpath_to_uri_fpath(fpath)
```

## Arguments

- fpath:

  character string, a local file path

## Value

character string, a URI-compatible file path
