# nat 1.8.27

This submission fixes compatibility with the forthcoming igraph 3.0.0, as
requested by the igraph maintainers. The father argument of igraph::dfs() and
igraph::bfs(), which will be defunct, has been replaced by parent.

With many thanks,

Greg Jefferis.

## Test environments

* local OS X install, R 4.6.1 with igraph 2.3.3
* local OS X install, R 4.6.1 with igraph development version (2.99.99.9064)

## R CMD check results

0 errors | 0 warnings | 1 note

* the note says that HTML validation was skipped because my local version of HTML
  Tidy is too old

## Reverse dependencies

I checked development versions of nat.nblast and nat.templatebrains and found no
new problems.
