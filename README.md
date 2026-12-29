# devforge <img src="man/figures/logo.png" align="right" height="138" alt="devforge logo" />

[![r_package](https://img.shields.io/github/r-package/v/bixverse/devforge?label=R_package&color=orange)](https://github.com/bixverse/devforge/blob/main/DESCRIPTION)
[![devforge status badge](https://bixverse.r-universe.dev/devforge/badges/version)](https://bixverse.r-universe.dev/devforge)
[![CI](https://github.com/bixverse/devforge/actions/workflows/R-cmd-check.yml/badge.svg)](https://github.com/bixverse/devforge/actions/workflows/R-cmd-check.yml)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
[![pkgdown](https://img.shields.io/badge/pkgdown-website-1b5e9f?logo=github)](https://bixverse.github.io/devforge/)

Development tooling for the bixverse family of R packages + others. Dev-time
only: it is never an `Imports:` of anything it generates.

## What it does

**First feature:**

Takes a declarative spec and writes both halves of the parameter wrapper
pattern: the `params_xxx()` constructor and its paired `checkXxxParams()` /
`assertXxxParams()` checkmate extension, with full roxygen. The generated files
are committed and are plain `checkmate` code.

```r
spec_kernel <- param_spec(
  name = "kernel",
  title = "Wrapper function for the diffusion kernel parameters",
  fields = list(
    sigma2 = p_dbl(1.0, doc = "Bandwidth parameter."),
    p = p_int(5L, range = "[1,)", doc = "Number of steps for the kernel.")
  )
)
```

Shared defaults blocks are merged rather than repeated. A `p_merge()` field
takes the caller's overrides, layers them over `params_knn_defaults()` and
splices the result flat into the returned list. The constructor asserts the
merged list against the rules of the base spec, and the checker picks up the
spliced elements with the same rules:

```r
spec_umap <- param_spec(
  name = "umap",
  title = "Wrapper function for the UMAP parameters",
  checker = "Umap",
  fields = list(
    n_epochs = p_int(range = "[1,)", integerish = TRUE, doc = "Epochs."),
    knn = p_merge("knn_defaults", doc = "Overrides for the kNN search.")
  )
)
```

`params_umap(n_epochs = 200L, knn = list(k = "a"))` errors in the constructor,
not three calls later. `drop` removes elements from the base before the merge,
`strict = TRUE` rejects names the base does not have.

Leave the default out of a field and the formal is required. `integerish`
accepts the `1000` a user types without the `L`.

Specs live in `inst/params/*.R`. Then:

```r
devforge::forge_params(".")      # writes R/*-generated.R and runs air
devforge::params_up_to_date(".") # the CI drift guard
devforge::use_drift_ci(".")      # adds that guard as a GitHub workflow
```

See `vignette("params")` for the escape hatches and the migration recipe.

**Second feature:**

`devforge::conda_recipe()` writes a rattler-build recipe from the DESCRIPTION,
for publishing the package to a conda channel.

## Installation

Simplest is to install from R-universe:

```r
install.packages(
  "devforge",
  repos = c("https://bixverse.r-universe.dev", "https://cloud.r-project.org")
)
```

---

<p align="center">
  <a href="https://github.com/bixverse">
    <picture>
      <source media="(prefers-color-scheme: dark)" srcset="https://raw.githubusercontent.com/bixverse/.github/main/profile/assets/bixverse-dark.png">
      <img alt="Part of bixverse" src="https://raw.githubusercontent.com/bixverse/.github/main/profile/assets/bixverse-light.png" width="240">
    </picture>
  </a>
</p>
