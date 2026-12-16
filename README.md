# graph-clustering

[![CI](https://github.com/jeremiepas/graph-clustering/actions/workflows/ci.yml/badge.svg)](https://github.com/jeremiepas/graph-clustering/actions/workflows/ci.yml)
[![Hackage](https://img.shields.io/hackage/v/graph-clustering.svg)](https://hackage.haskell.org/package/graph-clustering)
[![hackage.avionix](https://img.shields.io/endpoint?url=https%3A%2F%2Fgithub.com%2Fjeremiepas%2Fgraph-clustering%2Freleases%2Flatest%2Fdownload%2Fhackage-avionix.json)](https://hackage.avionix.space/package/graph-clustering)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE)

Modularization quality and clustering of a weighted file graph: agglomerative and Bunch search.

## Use it

Add the package to the `build-depends` of your cabal file:

```cabal
build-depends: graph-clustering ^>=0.1
```

## Example

```haskell
import Graph.Clustering

main :: IO ()
main = do
  let graph = fromWeightedEdges
        [ "api.ts", "db.ts", "util.ts", "ui.ts" ]
        [ ((0, 1), 3), ((0, 2), 1), ((2, 3), 2) ]
      partition = agglomerate Euclidean Average 2 graph
      quality = modularizationQuality graph partition
  print (groups partition)   -- file indices, grouped
  print (mqValue quality)    -- modularization quality
```

## Build and test

The compiler and cabal are pinned with [devenv](https://devenv.sh):

```bash
devenv shell -- lib-ci      # build, tests, cabal check, docs, and a build from the source tarball
devenv shell -- lib-test    # the tests only
```

Without devenv, a GHC listed in `tested-with` and `cabal test` are enough.

## Versions and releases

Versions follow the [Package Versioning Policy](https://pvp.haskell.org). Each release is a tag
`v<version>`, a GitHub release with the source tarball, and the same tarball on
[Hackage](https://hackage.haskell.org/package/graph-clustering). See [CHANGELOG.md](CHANGELOG.md).

## Contributing

Issues and pull requests are welcome: see [CONTRIBUTING.md](CONTRIBUTING.md). To report a
vulnerability, see [SECURITY.md](SECURITY.md).

## License

[MIT](LICENSE)
