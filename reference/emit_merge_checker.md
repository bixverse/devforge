# The checker for a list merged into a spec

Emitted once per spec that a
[`p_merge()`](https://bixverse.github.io/devforge/reference/p_merge.md)
field names. The constructors call its assertion on the merged list, so
an override of the wrong type fails there. Only the elements present are
checked, so it holds for a merge with `drop` too.

## Usage

``` r
emit_merge_checker(spec, specs = list())
```

## Arguments

- spec:

  A `devforge_spec`.

- specs:

  Named list of `devforge_spec` objects that merged fields may refer to.
  Defaults to an empty list.

## Value

Character vector of R source lines.
