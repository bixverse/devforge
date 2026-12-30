#!/bin/sh
# sccache treats any rustc call with --print as "not a compilation" and passes
# it through uncached. rextendr's Makevars put --print=native-static-libs into
# RUSTFLAGS, so without this every crate is compiled from scratch.
for arg do
  shift
  [ "$arg" = "--print=native-static-libs" ] || set -- "$@" "$arg"
done
exec "$DEVFORGE_SCCACHE" "$@"
