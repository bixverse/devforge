# The assertion that goes with a language merge base

Rewrites the base expression so that it returns an assertion instead of
a list: `params_<name>()` of a known spec becomes that spec's merge
assertion, through the branches of
[`switch()`](https://rdrr.io/r/base/switch.html), `if`, `(` and a single
statement `{`. Any other branch becomes `identity`, i.e. goes unchecked.

## Usage

``` r
merge_assert_expr(from, specs)
```

## Arguments

- from:

  Language object. The `from` of a
  [`p_merge()`](https://bixverse.github.io/devforge/reference/p_merge.md)
  field.

- specs:

  Named list of `devforge_spec` objects.

## Value

A language object, or `NULL` when no branch is a known spec.
