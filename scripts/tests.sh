#!/usr/bin/env bash
set -ex

WORKDIR=$(mktemp -d)
trap "rm -rf $WORKDIR" EXIT

cabal update
cabal build

ELM2NIX=$(cabal list-bin elm2nix)

git clone https://github.com/evancz/elm-todomvc.git $WORKDIR/elm-todomvc

checkfile() {
  if [ ! -e "$1" ]; then
    echo "file missing: $1"
    return 1
  fi
}

pushd $WORKDIR/elm-todomvc
  # elm refuses to build an application whose elm-version isn't exactly its own
  ELM_VERSION=$(nix-instantiate --eval --raw -E '(import <nixpkgs> {}).elmPackages.elm.version')
  sed -i "s/\"elm-version\": \"[^\"]*\"/\"elm-version\": \"$ELM_VERSION\"/" elm.json
  $ELM2NIX init > default.nix
  $ELM2NIX convert > elm-srcs.nix
  $ELM2NIX snapshot
  nix-build
  checkfile ./result/Main.html
popd
