# How many pipeline workers a node may run

The data pipeline uses at most half of a node's cores. Each ClimateNA
run is limited to one CPU (`--cpus 1`), so its CPU use is the number of
workers plus `reserved` (on the controlling node: the upload workers and
the main process).

## Usage

``` r
.cappedWorkers(requested, cores, reserved, where = "this node")
```

## Arguments

- requested:

  integer. Workers asked for.

- cores:

  integer. The node's cores.

- reserved:

  integer. Cores already in use by the pipeline on that node.

- where:

  character. The node, for the message.

## Value

integer: `requested`, or the cap when it is lower (with a message), and
at least 1.
