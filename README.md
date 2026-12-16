# openspec-parser

[![CI](https://github.com/jeremiepas/openspec-parser/actions/workflows/ci.yml/badge.svg)](https://github.com/jeremiepas/openspec-parser/actions/workflows/ci.yml)
[![Hackage](https://img.shields.io/hackage/v/openspec-parser.svg)](https://hackage.haskell.org/package/openspec-parser)
[![hackage.avionix](https://img.shields.io/endpoint?url=https%3A%2F%2Fgithub.com%2Fjeremiepas%2Fopenspec-parser%2Freleases%2Flatest%2Fdownload%2Fhackage-avionix.json)](https://hackage.avionix.space/package/openspec-parser)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE)

Read an OpenSpec workspace: changes, tasks, requirements and delta specs.

## Use it

Add the package to the `build-depends` of your cabal file:

```cabal
build-depends: openspec-parser ^>=0.1
```

## Example

```
import OpenSpec.Workspace.ChangeList
import OpenSpec.Workspace.SpecDiff

-- Read changes from a workspace.
changes <- readAllChangeInfos "/path/to/openspec"

-- Parse a spec file.
spec <- parseSpecFile "/path/to/spec.md"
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
[Hackage](https://hackage.haskell.org/package/openspec-parser). See [CHANGELOG.md](CHANGELOG.md).

## Contributing

Issues and pull requests are welcome: see [CONTRIBUTING.md](CONTRIBUTING.md). To report a
vulnerability, see [SECURITY.md](SECURITY.md).

## License

[MIT](LICENSE)
