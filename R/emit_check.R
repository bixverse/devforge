# checker emission -------------------------------------------------------------

#' The fields a spec's checker validates, merged fields expanded
#'
#' @description A merged field that names another spec is replaced by that
#' spec's own checker fields, recursively. A merged field with a language
#' `from` contributes nothing. When a name turns up twice the first one wins,
#' matching what `$` finds on the list that `c()` builds.
#'
#' @param spec A `devforge_spec`.
#' @param specs Named list of `devforge_spec` objects that merged fields may
#' refer to. Defaults to an empty list.
#'
#' @returns Named list of `devforge_field` objects in return order.
#'
#' @keywords internal
checker_fields <- function(spec, specs = list()) {
  checkmate::assertClass(spec, "devforge_spec")
  checkmate::assertList(specs, types = "devforge_spec")
  out <- list()
  for (name in spec_field_names(spec)) {
    field <- spec$fields[[name]]
    if (!identical(field$type, "merge")) {
      if (!name %in% names(out)) {
        out[[name]] <- field
      }
      next
    }
    if (!is.character(field$from)) {
      next
    }
    base <- specs[[field$from]]
    if (is.null(base)) {
      stop(sprintf(
        "Field `%s` of spec `%s` merges `%s`, which is not among the specs.",
        name,
        spec$name,
        field$from
      ))
    }
    inner <- checker_fields(base, specs)
    missing_drop <- setdiff(field$drop, names(inner))
    if (length(missing_drop) > 0L) {
      stop(sprintf(
        "Field `%s` of spec `%s` drops %s, which `%s` does not have.",
        name,
        spec$name,
        paste0("`", missing_drop, "`", collapse = ", "),
        field$from
      ))
    }
    inner <- inner[setdiff(names(inner), field$drop)]
    out <- c(out, inner[setdiff(names(inner), names(out))])
  }
  out
}

#' The qtest rule table for a spec
#'
#' @description Choice fields are left out: `apply_choice_rules()` already
#' implies a string scalar, so a qtest entry would be redundant. Free fields
#' carry no pattern at all.
#'
#' @inheritParams checker_fields
#'
#' @returns Named list mapping field name to qassert pattern. Possibly empty.
#'
#' @keywords internal
spec_qtest_rules <- function(spec, specs = list()) {
  ordered <- checker_fields(spec, specs)
  keep <- purrr::map_lgl(ordered, \(f) {
    !identical(f$type, "choice") && !is.null(field_qassert(f, for_check = TRUE))
  })
  purrr::map(ordered[keep], \(f) field_qassert(f, for_check = TRUE))
}

#' The choice rule table for a spec
#'
#' @inheritParams checker_fields
#'
#' @returns Named list mapping field name to allowed values. Possibly empty.
#'
#' @keywords internal
spec_choice_rules <- function(spec, specs = list()) {
  ordered <- checker_fields(spec, specs)
  keep <- purrr::map_lgl(ordered, \(f) identical(f$type, "choice"))
  purrr::map(ordered[keep], \(f) f$choices)
}

#' Source text for a named list of rules
#'
#' @param rules Named list of character vectors.
#' @param trailing_comma Boolean. Append a comma to the closing paren, for when
#' the list is one argument among several. Defaults to `FALSE`.
#'
#' @returns Character vector of R source lines, the opening `list(` included.
#'
#' @keywords internal
emit_rules_list <- function(rules, trailing_comma = FALSE) {
  checkmate::assertList(rules, names = "unique")
  checkmate::qassert(trailing_comma, "B1")
  entries <- paste0(
    sprintf("%s = %s", names(rules), purrr::map_chr(rules, deparse_value)),
    c(rep(",", length(rules) - 1L), "")
  )
  c("list(", indent(entries), if (trailing_comma) ")," else ")")
}

#' A guarded call that returns early on failure
#'
#' @param call_lines Character vector. The source of the call.
#'
#' @returns Character vector of R source lines.
#'
#' @keywords internal
emit_guarded <- function(call_lines) {
  c(
    paste0("res <- ", call_lines[[1L]]),
    call_lines[-1L],
    "if (!isTRUE(res)) {",
    indent("return(res)"),
    "}",
    ""
  )
}

#' The guarded rule table calls of a checker body
#'
#' @inheritParams checker_fields
#'
#' @returns Character vector of R source lines. Empty when no field of the
#' spec carries a rule.
#'
#' @keywords internal
emit_rule_guards <- function(spec, specs = list()) {
  checkmate::assertClass(spec, "devforge_spec")
  # The comma belongs on the end of the label line, not on one of its own.
  label_arg <- prefix_first("label = ", emit_string(spec$label))
  hint_arg <- character(0)
  if (!is.null(spec$hint)) {
    label_arg[length(label_arg)] <- paste0(label_arg[length(label_arg)], ",")
    hint_arg <- prefix_first("hint = ", emit_string(spec$hint))
  }
  body <- character(0)

  qtest_rules <- spec_qtest_rules(spec, specs)
  if (length(qtest_rules) > 0L) {
    body <- c(
      body,
      emit_guarded(c(
        "apply_qtest_rules(",
        indent("x,"),
        indent(emit_rules_list(qtest_rules, trailing_comma = TRUE)),
        indent(label_arg),
        indent(hint_arg),
        ")"
      ))
    )
  }

  choice_rules <- spec_choice_rules(spec, specs)
  if (length(choice_rules) > 0L) {
    body <- c(
      body,
      emit_guarded(c(
        "apply_choice_rules(",
        indent("x,"),
        indent(emit_rules_list(choice_rules, trailing_comma = TRUE)),
        indent(label_arg),
        indent(hint_arg),
        ")"
      ))
    )
  }

  body
}

#' The checker for a list merged into a spec
#'
#' @description Emitted once per spec that a [p_merge()] field names. The
#' constructors call its assertion on the merged list, so an override of the
#' wrong type fails there. Only the elements present are checked, so it holds
#' for a merge with `drop` too.
#'
#' @inheritParams checker_fields
#'
#' @returns Character vector of R source lines.
#'
#' @keywords internal
emit_merge_checker <- function(spec, specs = list()) {
  checkmate::assertClass(spec, "devforge_spec")
  check_name <- merge_checker_name(spec$name, "check")
  assert_name <- merge_checker_name(spec$name, "assert")
  c(
    sprintf("#' Check the elements merged into [params_%s()]", spec$name),
    "#'",
    "#' @param x Named list. The merged elements.",
    "#'",
    "#' @returns `TRUE` if the check was successful, otherwise a",
    "#' checkmate-style error string.",
    "#'",
    "#' @keywords internal",
    sprintf("%s <- function(x) {", check_name),
    indent(c(emit_rule_guards(spec, specs), "return(TRUE)")),
    "}",
    "",
    sprintf("#' Assert the elements merged into [params_%s()]", spec$name),
    emit_assert_roxygen(check_name),
    emit_assert_fn(assert_name, check_name)
  )
}

#' Name of the generated checker for a merged list
#'
#' @param from String. The name of the spec that is merged into.
#' @param prefix String. `"check"` or `"assert"`.
#'
#' @returns String. The function name.
#'
#' @keywords internal
merge_checker_name <- function(from, prefix) {
  checkmate::qassert(from, "S1")
  checkmate::assertChoice(prefix, c("check", "assert"))
  paste0(prefix, to_pascal_case(from), "Elements")
}

#' The assertion that goes with a language merge base
#'
#' @description Rewrites the base expression so that it returns an assertion
#' instead of a list: `params_<name>()` of a known spec becomes that spec's
#' merge assertion, through the branches of `switch()`, `if`, `(` and a single
#' statement `{`. Any other branch becomes `identity`, i.e. goes unchecked.
#'
#' @param from Language object. The `from` of a [p_merge()] field.
#' @param specs Named list of `devforge_spec` objects.
#'
#' @returns A language object, or `NULL` when no branch is a known spec.
#'
#' @keywords internal
merge_assert_expr <- function(from, specs) {
  checkmate::assertList(specs, types = "devforge_spec")
  fn <- ""
  if (is.call(from) && is.name(from[[1L]])) {
    fn <- as.character(from[[1L]])
  }
  spec_name <- sub("^params_", "", fn)
  if (startsWith(fn, "params_") && spec_name %in% names(specs)) {
    return(as.name(merge_checker_name(spec_name, "assert")))
  }
  branches <- switch(
    fn,
    "switch" = ,
    "if" = seq_along(from)[-(1:2)],
    "(" = 2L,
    "{" = if (length(from) == 2L) 2L,
    NULL
  )
  known <- FALSE
  for (i in branches) {
    # an empty switch arm falls through to the next one
    if (identical(from[[i]], quote(expr = ))) {
      next
    }
    branch <- merge_assert_expr(from[[i]], specs)
    known <- known || !is.null(branch)
    from[[i]] <- if (is.null(branch)) quote(identity) else branch
  }
  if (known) from
}

#' The specs that merged fields refer to
#'
#' @param specs Named list of `devforge_spec` objects.
#'
#' @returns The subset of `specs` that a [p_merge()] field merges into, in spec
#' order.
#'
#' @keywords internal
merged_specs <- function(specs) {
  checkmate::assertList(specs, types = "devforge_spec")
  from <- purrr::map(specs, \(s) {
    purrr::map(s$fields, \(f) if (is.character(f$from)) f$from)
  })
  from <- unlist(from, use.names = FALSE)
  missing_from <- setdiff(from, names(specs))
  if (length(missing_from) > 0L) {
    stop(sprintf(
      "Merged %s not among the specs.",
      paste0("`", missing_from, "`", collapse = ", ")
    ))
  }
  picked <- purrr::map(specs, \(s) {
    purrr::map(s$fields, \(f) {
      if (is.language(f$from)) all.names(merge_assert_expr(f$from, specs))
    })
  })
  is_picked <- purrr::map_lgl(names(specs), \(nm) {
    merge_checker_name(nm, "assert") %in% unlist(picked, use.names = FALSE)
  })
  specs[names(specs) %in% from | is_picked]
}

#' The roxygen body of a generated assertion, without its title
#'
#' @param check_name String. The checker the assertion wraps.
#'
#' @returns Character vector of roxygen lines.
#'
#' @keywords internal
emit_assert_roxygen <- function(check_name) {
  checkmate::qassert(check_name, "S1")
  c(
    "#'",
    sprintf("#' @inheritParams %s", check_name),
    "#' @param .var.name Name of the checked object to print in assertions.",
    "#' @param add Collection to store assertion messages. See",
    "#' [checkmate::makeAssertCollection()].",
    "#'",
    "#' @returns Invisibly returns the checked object if the assertion is",
    "#' successful.",
    "#'",
    "#' @keywords internal"
  )
}

#' The definition of a generated assertion
#'
#' @param assert_name String. The assertion's name.
#' @param check_name String. The checker it wraps.
#'
#' @returns Character vector of R source lines.
#'
#' @keywords internal
emit_assert_fn <- function(assert_name, check_name) {
  checkmate::qassert(assert_name, "S1")
  checkmate::qassert(check_name, "S1")
  prefix_first(
    paste0(assert_name, " <- "),
    emit_call(
      "checkmate::makeAssertionFunction",
      list(check_name),
      budget = 80L - nchar(assert_name) - 4L
    )
  )
}

#' A generated `check*Params()` and its assertion sibling
#'
#' @inheritParams checker_fields
#'
#' @returns Character vector of R source lines, or an empty vector when the
#' spec declares no checker.
#'
#' @keywords internal
emit_checker <- function(spec, specs = list()) {
  checkmate::assertClass(spec, "devforge_spec")
  if (is.null(spec$checker)) {
    return(character(0))
  }
  check_name <- paste0("check", spec$checker, "Params")
  assert_name <- paste0("assert", spec$checker, "Params")

  shape_args <- list(
    "x",
    emit_char_vector(names(checker_fields(spec, specs)))
  )
  if (spec$strict_names) {
    shape_args <- c(shape_args, list("strict = TRUE"))
  }
  body <- emit_guarded(emit_call("check_list_shape", shape_args))

  body <- c(body, emit_rule_guards(spec, specs))

  if (!is.null(spec$extra_check)) {
    body <- c(body, deparse_block(spec$extra_check), "")
  }
  body <- c(body, "return(TRUE)")

  formals_src <- paste(
    c("x", names(spec$checker_args)),
    collapse = ", "
  )
  if (length(spec$checker_args) > 0L) {
    formals_src <- paste(
      c(
        "x",
        sprintf(
          "%s = %s",
          names(spec$checker_args),
          purrr::map_chr(spec$checker_args, deparse_value)
        )
      ),
      collapse = ", "
    )
  }

  roxygen <- c(
    sprintf("#' Check %s", spec$label),
    "#'",
    wrap_roxygen(
      sprintf(
        "Checkmate extension for the output of %s.",
        paste(
          sprintf("[params_%s()]", spec$covers %||% spec$name),
          collapse = " and "
        )
      ),
      prefix = "#' @description "
    ),
    "#'",
    "#' @param x The object to check.",
    if (length(spec$checker_args) > 0L) {
      purrr::imap_chr(spec$checker_args, \(value, name) {
        sprintf("#' @param %s Extra context for the check.", name)
      }) |>
        unname()
    },
    "#'",
    "#' @returns `TRUE` if the check was successful, otherwise a",
    "#' checkmate-style error string.",
    "#'",
    "#' @keywords internal"
  )

  assert_roxygen <- c(
    sprintf("#' Assert %s", spec$label),
    emit_assert_roxygen(check_name)
  )

  out <- c(
    roxygen,
    sprintf("%s <- function(%s) {", check_name, formals_src),
    indent(body),
    "}",
    "",
    assert_roxygen,
    emit_assert_fn(assert_name, check_name)
  )
  if (spec$test_fn) {
    out <- c(
      out,
      "",
      sprintf("#' Test %s", spec$label),
      "#'",
      sprintf("#' @inheritParams %s", check_name),
      "#'",
      "#' @returns Boolean. `TRUE` if the check was successful, otherwise",
      "#' `FALSE`.",
      "#'",
      "#' @keywords internal",
      prefix_first(
        paste0("test", spec$checker, "Params <- "),
        emit_call(
          "checkmate::makeTestFunction",
          list(check_name),
          budget = 80L - nchar(spec$checker) - 14L
        )
      )
    )
  }
  out
}
