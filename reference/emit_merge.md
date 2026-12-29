# The statement that merges a field into its base

`name <- utils::modifyList(base, name, keep.null = TRUE)`, with the
overrides layered between the base and the caller's list when there are
any. With `drop` or `strict` the base is bound to `<name>_base` first,
so elements can be removed from it and the caller's names checked
against it. When the base is another spec, the merged elements are
asserted against that spec's rules. For a language base that picks
between specs the assertion is picked the same way and bound to
`<name>_assert`. That happens before the merge, as the base may be
picked on the caller's list itself.

## Usage

``` r
emit_merge(field, name, specs = list())
```

## Arguments

- field:

  A `devforge_field` of type `"merge"`.

- name:

  String. The field name.

- specs:

  Named list of `devforge_spec` objects a language base may refer to.
  Defaults to an empty list.

## Value

Character vector of R source lines.
