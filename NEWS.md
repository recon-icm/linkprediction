# linkprediction 2.0.0

## Breaking changes

- `proxfun()` now throws an error if the graph has loops or multiple edges, as
  the proximity indices are defined for simple graphs. Previously most of the
  methods silently returned scores that did not match their definitions, and
  method `"ra"` failed with "Unknown vertex selected". Use `igraph::simplify()`
  to remove loops and multiple edges before calling `proxfun()` (#24, #32, #39).

## Bug fixes

- Method `"lhn_global"` now always uses the largest eigenvalue of the adjacency
  matrix, as documented. Previously it could use the smallest one instead,
  mostly for bipartite graphs, so that scores differed between calls (#41).

## Other changes

- Compatibility with igraph 3.0.0:
  - Functions removed from igraph are no longer used (#37, #38).
  - Weights of loops in graphs returned with `value = "graph"` do not depend on
    the version of igraph (#39).
