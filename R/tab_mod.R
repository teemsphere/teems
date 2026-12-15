#' @keywords internal
#' @noRd
.tab_mod <- function(input,
                     model,
                     call) {
  UseMethod(".tab_mod")
}

#' @importFrom purrr pluck
#' @importFrom stats na.omit
#' @keywords internal
#' @noRd
#' @method .tab_mod data.frame
#' @export
.tab_mod.data.frame <- function(input,
                                model,
                                call) {

  nme <- attr(input, "name")
  model <- .formula_collapse(
    model = model,
    nme = nme,
    call = call
  )
  r_idx <- .formula_lhs_rows(model, nme)
  purrr::pluck(model, "type", r_idx) <- "Read"
  purrr::pluck(model, "name", r_idx) <- nme
  model[which(model$name == nme), ]$header <- nme
  purrr::pluck(model, "ls_upper_idx", r_idx) <- NULL
  purrr::pluck(model, "ls_mixed_idx", r_idx) <- NULL
  purrr::pluck(model, "header", r_idx) <- nme

  param <- .qual_is_parameter(model[(model$name == nme) & (model$type == "Coefficient"), ]$qualifier_list)

  if (param) {
    files <- stats::na.omit(model[.qual_is_parameter(model$qualifier_list), ]$file)
    file <- names(which.max(table(files)))
  } else {
    files <- stats::na.omit(model[!.qual_is_parameter(model$qualifier_list) & (model$type == "Coefficient"), ]$file)
    file <- names(which.max(table(files)))
  }

  model[which(model$name == nme), ]$file <- file
  purrr::pluck(model, "definition", r_idx) <- NULL
  purrr::pluck(model, "subsets", r_idx) <- NULL
  purrr::pluck(model, "comp1", r_idx) <- NA
  purrr::pluck(model, "comp2", r_idx) <- NA
  purrr::pluck(model, "tab", r_idx) <- paste(
    "Read",
    nme,
    "from file",
    file, "header",
    paste0("\"", nme, "\";")
  )
  
  return(model)
}

#' @importFrom purrr pluck map2_chr map_chr
#' @keywords internal
#' @noRd
#' @method .tab_mod numeric_read
#' @export
.tab_mod.numeric_read <- function(input,
                                  model,
                                  call) {
  nme <- attr(input, "name")
  r_idx <- which(model$name == nme & model$type == "Read")
  purrr::pluck(model, "type", r_idx) <- "Formula"
  purrr::pluck(model, "name", r_idx) <- NA
  purrr::pluck(model, "header", r_idx) <- NA
  purrr::pluck(model, "file", r_idx) <- NA

  hybrid_sets <- model[which(model$name == nme), ]$ls_mixed_idx[[1]]
  sub_idx <- purrr::map_chr(hybrid_sets, \(s) {
    substr(s, nchar(s), nchar(s))
  })
  comp1 <- paste0(nme, "(", paste0(sub_idx, collapse = ","), ")")
  purrr::pluck(model, "comp1", r_idx) <- comp1
  num_txt <- .tab_number(input)
  purrr::pluck(model, "comp2", r_idx) <- num_txt
  stnd_sets <- model[which(model$name == nme), ]$ls_upper_idx[[1]]
  sets <- paste0(purrr::map2_chr(stnd_sets, sub_idx, \(upper, lower) {
    paste0(c("(all", lower, paste0(upper, ")")), collapse = ",")
  }), collapse = "")
  purrr::pluck(model, "tab", r_idx) <- paste("Formula", sets, comp1, "=", paste0(num_txt, ";"))
  return(model)
}

#' @keywords internal
#' @noRd
#' @method .tab_mod numeric_formula
#' @export
.tab_mod.numeric_formula <- function(input,
                                     model,
                                     call) {
  nme <- attr(input, "name")
  n_formula <- length(.formula_lhs_rows(model, nme))
  model <- .formula_collapse(
    model = model,
    nme = nme,
    call = call
  )
  r_idx <- .formula_lhs_rows(model, nme)
  num_txt <- .tab_number(input)

  if (n_formula > 1L) {
    uniform <- .formula_uniform(
      model = model,
      nme = nme,
      num_txt = num_txt
    )
    model$tab[r_idx] <- uniform$tab
    model$comp1[r_idx] <- uniform$comp1
    model$comp2[r_idx] <- num_txt
    return(model)
  }

  groups <- .parse_formula_header(model$tab[r_idx])$groups
  quantifiers <- if (length(groups) > 0L) {
    paste(groups, collapse = "")
  } else {
    NULL
  }
  model$tab[r_idx] <- paste(
    c("Formula", quantifiers, model$comp1[r_idx], "=", paste0(num_txt, ";")),
    collapse = " "
  )
  model[r_idx, ]$comp2 <- num_txt
  return(model)
}
