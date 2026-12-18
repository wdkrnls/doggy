# doggy

The goal of doggy is to make bipartite networks easier to capture and act
on in a tidy, efficient way. Bipartite graphs — two distinct sets of
nodes with edges only between the sets — are common in science (samples
and measurements, genes and conditions, documents and terms). doggy
provides a small grammar for defining, reading, decorating, and
summarizing this kind of data.

## Installation

You can install the development version of doggy like so:

``` r
setwd("path/to/doggy")
devtools::install()
```

## Functionality

Key functions include:

- `dg_definition()` / `bg_definition()` — define a (bipartite) graph
  structure.
- `read_dg()`, `read_bg()`, `read_tbg()` — read graph data into the
  package's representation.
- `dg_bipartite_graph()` — construct the bipartite graph object.
- `dg_edgelist()`, `dg_edge_census()`, `dg_node_census()` — extract edges
  and summarize node/edge structure.
- `dg_layout()` — compute a layout for visualization.
- `dg_decorate()` — attach attributes to graph elements.

### Example

``` r
library(doggy)

# See ?dg_definition and the included vignette for the data format and a
# complete worked example.
```

Please see the included vignette for a full walkthrough of the data
format and the available combinators.

## Status

This package is provided as-is. We welcome issues and pull requests but
cannot guarantee response times.
