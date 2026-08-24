# spdx-lookup

A small command-line SPDX license lookup tool written in Haskell.

## Features

* Fetch SPDX license text
* Search the SPDX license list
* Open licenses in a pager
* Uses the official SPDX license-list-data repository

## Usage

### Fetch a license

```sh
spdx fetch MIT
```

Prints the full license text.

### Search licenses

```sh
spdx search mit
```

Searches license identifiers and names.

Example:

```text
MIT	MIT License
MPL-2.0	Mozilla Public License 2.0
```

### Check a license

```sh
spdx check MIT
```

Opens the license text in `$PAGER`.

If `$PAGER` is not set, `less` is used.

## Building

You need:

* GHC
* Cabal

Build with:

```sh
cabal build
```

Run directly with:

```sh
cabal run spdx-lookup -- search mit
```

You might want to install it,

```sh
cabal install
```
