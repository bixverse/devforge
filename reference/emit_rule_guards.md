# The guarded rule table calls of a checker body

The guarded rule table calls of a checker body

## Usage

``` r
emit_rule_guards(spec, specs = list())
```

## Arguments

- spec:

  A `devforge_spec`.

- specs:

  Named list of `devforge_spec` objects that merged fields may refer to.
  Defaults to an empty list.

## Value

Character vector of R source lines. Empty when no field of the spec
carries a rule.
