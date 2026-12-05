# SQLite `file:` URI that opens `dbfile` immutably

POSIX paths give `file:///home/...`; Windows paths give `file:///C:/...`
(backslashes become `/`, the drive colon stays). The rest of the path is
percent-encoded.

## Usage

``` r
sqlite_immutable_uri(dbfile)
```
