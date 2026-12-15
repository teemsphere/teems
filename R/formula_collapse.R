#' @keywords internal
#' @noRd
.formula_collapse <- function(model,
                              nme,
                              call) {
  r_idx <- .formula_lhs_rows(model, nme)
  if (length(r_idx) < 2L) {
    return(model)
  }

  n_formula <- length(r_idx)
  span <- setdiff(seq(r_idx[1], r_idx[n_formula]), r_idx)
  span <- span[model$type[span] %in% c("Formula", "Assertion", "Write", "Display")]
  token <- paste0("(?<![A-Za-z0-9_@])", nme, "(?![A-Za-z0-9_@])")
  reads <- span[grepl(token, model$tab[span], ignore.case = TRUE, perl = TRUE)]

  if (length(reads) > 0L) {
    between <- model$tab[reads]
    .cli_action(model_err$formula_between,
      action = c("abort", "inform"),
      call = call
    )
  }

  model <- model[-r_idx[-1], ]
  return(model)
}

#' @importFrom purrr map_chr map2_chr
#' @keywords internal
#' @noRd
.formula_uniform <- function(model,
                             nme,
                             num_txt) {
  decl <- which(model$name %in% nme & model$type %in% "Coefficient")[1]
  mixed <- model$ls_mixed_idx[[decl]]
  upper <- model$ls_upper_idx[[decl]]

  if (length(upper) %=% 0L) {
    uniform <- list(
      comp1 = nme,
      tab = paste("Formula", nme, "=", paste0(num_txt, ";"))
    )
    return(uniform)
  }

  sub_idx <- purrr::map_chr(mixed, \(s) {
    substr(s, nchar(s), nchar(s))
  })
  comp1 <- paste0(nme, "(", paste0(sub_idx, collapse = ","), ")")
  quantifiers <- paste0(purrr::map2_chr(upper, sub_idx, \(set, idx) {
    paste0("(all,", idx, ",", set, ")")
  }), collapse = "")
  uniform <- list(
    comp1 = comp1,
    tab = paste("Formula", quantifiers, comp1, "=", paste0(num_txt, ";"))
  )
  return(uniform)
}
