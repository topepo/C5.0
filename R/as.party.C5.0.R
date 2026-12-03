#' Plot a decision tree
#'
#' Plot a decision tree.
#'
#'
#' @param x an object of class `C5.0`
#' @param trial an integer for how many boosting iterations are
#'  used for prediction. NOTE: the internals of `C5.0` are
#'  zero-based so to get the initial decision tree you must use
#'  `trial = 0`. If `trial` is set too large, it is reset
#'  to the largest value and a warning is given.
#' @param subtree an optional integer that can be used to isolate
#'  nodes below the specified split. See
#'  [partykit::party()] for more details.
#' @param ...  options passed to [partykit::plot.party()]
#' @return No value is returned; a plot is rendered.
#' @author Mark Culp, Max Kuhn
#' @seealso [C5.0()], [partykit::party()]
#' @references Quinlan R (1993). C4.5: Programs for Machine
#'  Learning. Morgan Kaufmann Publishers,
#'  \url{http://www.rulequest.com/see5-unix.html}
#' @keywords models
#' @examples
#'
#' mod1 <- C5.0(Species ~ ., data = iris)
#' plot(mod1)
#' plot(mod1, subtree = 3)
#'
#'
#' mod2 <- C5.0(Species ~ ., data = iris, trials = 10)
#' plot(mod2) ## should be the same as above
#'
#' ## plot first weighted tree
#' plot(mod2, trial = 1)
#'
#' @export
#' @method plot C5.0
plot.C5.0 <- function(x, trial = 0, subtree = NULL, ...) {
  if (x$rules != "") {
    cli_abort("Only tree models can be plotted, not rule-based models.")
  }
  if (trial > x$trials["Actual"] - 1) {
    cli_warn(c(
      "Only {x$trials['Actual']} trial{?s} {?is/are} in the model.",
      "i" = "Setting {.arg trial} to {x$trials['Actual'] - 1} (the plot code is zero-based)."
    ))
    trial <- x$trials["Actual"] - 1
  }
  x <- as.party(x, trial = trial)
  if (!is.null(subtree)) {
    if (subtree < 0 || subtree > length(x)) {
      cli_abort(
        "{.arg subtree} must be between 0 and {length(x)}, not {.val {subtree}}."
      )
    } else {
      x <- x[subtree]
    }
  }
  if (any(names(list(...)) == "trials")) {
    cli_warn(c(
      "The option {.arg trials} was passed and will be ignored.",
      "i" = "Did you mean to use {.arg trial}?"
    ))
  }
  plot(x, ...)
}

# The training data of a formula fit, as `as.party.C5.0()` needs them: the
# predictors, then the outcome under its own name, then `(weights)`. This is
# not a `model.frame()` method: up to version 0.2.0 it was not registered, and
# other packages call `model.frame()` on C5.0 fits and expect a standard model
# frame (with a `terms` attribute) from the default method.
c50_model_frame <- function(object) {
  if (!is.null(object$model)) {
    return(object$model)
  }
  mf <- object$call
  mf <- mf[c(
    1L,
    match(
      c("formula", "data", "subset", "na.action", "weights"),
      names(mf),
      0L
    )
  )]
  if (is.null(mf$na.action)) {
    mf$na.action <- na.omit
  }
  mf$drop.unused.levels <- FALSE
  mf[[1L]] <- as.name("model.frame")
  if (!is.null(environment(object$Terms))) {
    env <- environment(object$Terms)
  } else {
    env <- parent.frame()
  }
  mf <- eval(mf, env)

  term_info <- terms(mf)
  # Now we want to get the appropriate columns back in a certain
  # order and with some potential name changes.

  # First get the predictors
  x_names <- labels(term_info)
  # in case of non-standard names:
  x_names <- gsub("`", "", x_names)
  dat <- mf[, x_names, drop = FALSE]
  # Add the outcome column with the right name
  all_names <- all.vars(attr(term_info, "predvars"))
  y_name <- all_names[attr(term_info, "response")]
  dat[[y_name]] <- model.response(mf)
  # Potentially get weights
  wts <- model.weights(mf)
  if (!is.null(wts)) {
    dat$`(weights)` <- wts
  }

  return(dat)
}


#' Convert C5.0 object to party format
#'
#' The tree is read from the saved model (the `tree` element of the fit), so
#' split values have the same precision as the ones used by `predict()`.
#'
#' @param obj A `C5.0` class object'
#' @param trial An integer for the specific tree to plot.
#' @param data An optional data frame with the predictors. It is used in place
#'  of the training set, which is otherwise found by evaluating the model
#'  call again. Use it when the training set is no longer available (e.g., the
#'  model was fit inside of a function or was butchered). For models fit with
#'  the formula method, the outcome is also used if `data` has it. Models fit
#'  with `x` and `y` do not know the name of the outcome, so the result has
#'  no outcome data and is a plain `party` object.
#' @param ... Not currently used.
#' @return A `party` object
#' @details
#' Each split of a C5.0 tree has a branch for values that are "not
#' applicable". Data that come from R never take that branch (a missing
#' value is passed down all of the branches by `predict()`), so it is not
#' included in the `party` object.
#'
#' C5.0 compares numeric values to a split point after they are rounded to
#' single precision. The split points in the `party` object are the ones that
#' C5.0 prints, unless a value in the data is so close to a split point that
#' the rounding changes its branch; that split then has a slightly larger
#' split point (e.g., 206.0000076 and not 206) so that the data are in the
#' same nodes as with `predict()`.
#' @keywords internal
#' @method as.party C5.0
#' @export
#' @export as.party.C5.0
as.party.C5.0 <- function(obj, trial = 0, data = NULL, ...) {
  error_call <- rlang::current_env()

  if (!identical(obj$rules, "")) {
    cli_abort(
      "Only tree models can be converted, not rule-based models.",
      call = error_call
    )
  }
  if (
    !is.numeric(trial) ||
      length(trial) != 1 ||
      is.na(trial) ||
      trial < 0 ||
      trial != floor(trial)
  ) {
    cli_abort(
      "{.arg trial} must be a whole number that is zero or larger, not
       {.val {trial}}.",
      call = error_call
    )
  }
  num_trials <- as.vector(obj$trials)[2]
  if (trial > num_trials - 1) {
    trial <- num_trials - 1
  }

  nodes <- c50_tree_nodes(obj$tree)
  rows <- which(nodes$tree == trial + 1)
  if (length(rows) == 0) {
    cli_abort(
      "The tree for trial {trial} was not found in the model.",
      call = error_call,
      .internal = TRUE
    )
  }

  dat <- c50_party_data(obj, data, call = error_call)
  lvls <- c50_predictor_levels(obj, dat$x)
  for (j in which(lengths(lvls) > 0)) {
    dat$x[[j]] <- factor(as.character(dat$x[[j]]), levels = lvls[[j]])
  }

  pn <- c50_party_node(nodes, rows[1], dat$x, lvls, error_call)
  pn <- as.partynode(pn$node, from = 1L)

  fitted <- data.frame(
    "(fitted)" = fitted_node(pn, data = dat$x),
    check.names = FALSE
  )
  proto <- dat$x[0L, , drop = FALSE]
  if (!is.null(dat$y)) {
    fitted[["(response)"]] <- dat$y
    proto[[dat$y_name]] <- dat$y[0L]
  }
  if (!is.null(dat$weights)) {
    fitted[["(weights)"]] <- dat$weights
    proto[["(weights)"]] <- dat$weights[0L]
  }

  res <- party(
    pn,
    data = proto,
    fitted = fitted,
    terms = dat$terms,
    info = list(method = "C5.0")
  )
  if (!is.null(dat$y)) {
    class(res) <- c("constparty", class(res))
  }
  res
}

# ------------------------------------------------------------------------------
# The saved model
#
# The `tree` element of a fit is the text of the `.tree` file of the
# command-line program (written by `OutTree()` in src/modelfiles.c). After two
# header lines, there is one line per node with `key="value"` pairs:
#
#   type="2" class="b" freq="60,40" att="x1" forks="3" cut="0.5"
#
# * `type` is 0 for a terminal node, 1 for a split with one branch per level
#   of a factor, 2 for a split of a numeric predictor at `cut`, and 3 for a
#   split on groups of levels (one `elts="a","b"` group per branch).
# * The nodes are in pre-order (a node, then each of its `forks` branches).
#   Boosted models have one tree after another without a separator.
# * A double quote or a backslash in a value has a backslash before it.
#
# The text can have many thousands of lines, so each field is taken from all
# of the lines at once.

c50_text_value <- '"((?:[^"\\\\]|\\\\.)*)"'

c50_text_unescape <- function(x) {
  gsub("\\\\(.)", "\\1", x, perl = TRUE)
}

# The value of `key` for each line (NA when the line does not have it)
c50_text_field <- function(lines, key) {
  pattern <- paste0("(?:^| )", key, "=", c50_text_value)
  m <- regexpr(pattern, lines, perl = TRUE)
  start <- attr(m, "capture.start")[, 1]
  stop <- start + attr(m, "capture.length")[, 1] - 1L
  res <- c50_text_unescape(substring(lines, start, stop))
  res[m < 0] <- NA_character_
  res
}

# The groups of factor levels for each line: a list with one character vector
# per `elts` group, or NULL for lines without them.
c50_text_elts <- function(lines) {
  res <- vector("list", length(lines))
  has_elts <- grepl('elts="', lines, fixed = TRUE)
  if (!any(has_elts)) {
    return(res)
  }

  elts_lines <- lines[has_elts]
  group_pattern <- paste0("elts=", c50_text_value, "(?:,", c50_text_value, ")*")
  groups <- regmatches(
    elts_lines,
    gregexpr(group_pattern, elts_lines, perl = TRUE)
  )
  flat <- unlist(groups)
  values <- regmatches(flat, gregexpr(c50_text_value, flat, perl = TRUE))
  values <- lapply(values, function(x) {
    c50_text_unescape(substring(x, 2L, nchar(x) - 1L))
  })
  line_id <- rep(seq_along(groups), lengths(groups))
  line_id <- factor(line_id, levels = seq_along(groups))
  res[has_elts] <- unname(split(values, line_id))
  res
}

# The tree that each node is in. A tree ends when all of the branches of its
# splits have their nodes.
c50_tree_index <- function(forks) {
  res <- integer(length(forks))
  open <- 0L
  current <- 0L
  for (i in seq_along(forks)) {
    if (open == 0L) {
      current <- current + 1L
      open <- 1L
    }
    res[i] <- current
    open <- open - 1L + forks[i]
  }
  res
}

# The nodes of all of the trees, as a list of vectors with one element per
# node. `forks` is zero for terminal nodes.
c50_tree_nodes <- function(tree_text) {
  lines <- strsplit(tree_text, "\n", fixed = TRUE)[[1]]
  lines <- lines[startsWith(lines, "type=")]

  type <- c50_text_field(lines, "type")
  forks <- as.integer(c50_text_field(lines, "forks"))
  forks[is.na(forks) | type == "0"] <- 0L

  list(
    type = type,
    att = c50_text_field(lines, "att"),
    forks = forks,
    cut = as.numeric(c50_text_field(lines, "cut")),
    elts = c50_text_elts(lines),
    tree = c50_tree_index(forks)
  )
}

# The break of a numeric split that sends each value down the same branch as
# `predict()` does.
#
# The C code stores the predictors and the cut point with single precision
# (`ContValue` in src/defns.h). A value goes to the lower branch when it is
# not above the cut point after it is rounded to single precision. That is
# the same as a comparison of the original (double precision) value to the
# halfway point between the cut point and the next single precision number.
c50_cut_break <- function(cut) {
  cut <- readBin(writeBin(cut, raw(), size = 4L), "numeric", size = 4L)
  if (cut == 0 || !is.finite(cut)) {
    return(cut)
  }
  exponent <- floor(log2(abs(cut)))
  if (cut < 0 && abs(cut) == 2^exponent) {
    # The numbers above a negative power of two are closer together
    exponent <- exponent - 1
  }
  cut + 2^(exponent - 24)
}

# The break to use for a numeric split: the cut point as C5.0 prints it when
# that sends every value in `values` down the same branch as the exact break
# does, and the exact break otherwise. The exact break has digits that are
# not in the printed cut point (e.g. 206.0000076 for a cut point of 206), so
# it is only used when it is needed.
c50_split_break <- function(cut, values) {
  exact <- c50_cut_break(cut)
  values <- values[!is.na(values)]
  if (identical(values <= cut, values <= exact)) {
    return(cut)
  }
  exact
}

# Convert the node in `row` and the nodes below it. `x` has the predictors,
# in the order of the model.
#
# The first branch of a numeric split and of a split with one branch per
# level is for "not applicable" values, and so is a group of levels that has
# no levels of the factor (it is written as "N/A"). These branches are
# dropped; see the details of `?as.party.C5.0`.
#
# Returns the node and the row of the next node that is not below it.
c50_party_node <- function(nodes, row, x, lvls, call) {
  forks <- nodes$forks[row]
  next_row <- row + 1L
  if (forks == 0L) {
    return(list(node = partynode(1L), next_row = next_row))
  }

  kids <- vector("list", forks)
  for (i in seq_len(forks)) {
    kid <- c50_party_node(nodes, next_row, x, lvls, call)
    kids[[i]] <- kid$node
    next_row <- kid$next_row
  }

  att <- nodes$att[row]
  varid <- match(att, names(x))
  if (is.na(varid)) {
    cli_abort(
      "The tree splits on {.val {att}}, which is not a predictor.",
      call = call,
      .internal = TRUE
    )
  }

  if (nodes$type[row] == "2") {
    keep <- c(forks - 1L, forks)
    split <- partysplit(
      varid,
      breaks = c50_split_break(nodes$cut[row], x[[varid]]),
      right = TRUE
    )
  } else {
    att_lvls <- lvls[[varid]]
    if (nodes$type[row] == "1") {
      index <- seq_along(att_lvls) + 1L
    } else {
      groups <- nodes$elts[[row]]
      index <- rep(NA_integer_, length(att_lvls))
      for (i in seq_along(groups)) {
        index[att_lvls %in% groups[[i]]] <- i
      }
    }
    keep <- sort(unique(index))
    if (length(att_lvls) == 0 || any(keep > forks)) {
      cli_abort(
        "The levels of {.val {att}} do not match the ones in the tree.",
        call = call
      )
    }
    split <- partysplit(varid, index = match(index, keep))
  }

  kids <- kids[keep]
  if (length(kids) == 1) {
    return(list(node = kids[[1]], next_row = next_row))
  }
  list(node = partynode(1L, split = split, kids = kids), next_row = next_row)
}

# The levels of each predictor, in the order of `obj$predictors`: a character
# vector for factor (or character) predictors and NULL for numeric ones.
c50_predictor_levels <- function(obj, x) {
  spec <- obj$spec
  if (is.null(spec)) {
    # Fits from versions before 1.0.0 do not have the spec
    return(unname(lapply(x, levels)))
  }
  lvls <- spec$levels
  lvls[!spec$discrete] <- list(NULL)
  lvls
}

# The data for the party object: the predictors (`x`, with the columns in
# the order of `obj$predictors`) and, when they are known, the outcome (`y`),
# its name, and the case weights.
c50_party_data <- function(obj, data, call) {
  if (!is.null(data) && !is.data.frame(data)) {
    cli_abort(
      "{.arg data} must be a data frame, not {.obj_type_friendly {data}}.",
      call = call
    )
  }
  if (is.null(obj$Terms)) {
    return(c50_party_data_default(obj, data, call))
  }
  c50_party_data_formula(obj, data, call)
}

c50_party_data_formula <- function(obj, data, call) {
  term_info <- obj$Terms
  y_name <- all.vars(attr(term_info, "predvars"))[attr(term_info, "response")]
  num_x <- length(obj$predictors)
  weights <- NULL

  if (is.null(data)) {
    mf <- c50_training_data(c50_model_frame(obj), call)
    y <- mf[[y_name]]
    weights <- mf[["(weights)"]]
    x <- mf[seq_len(num_x)]
  } else {
    y_expr <- attr(term_info, "variables")[[attr(term_info, "response") + 1L]]
    has_y <- all(all.vars(y_expr) %in% names(data))
    data_terms <- term_info
    if (!has_y) {
      data_terms <- delete.response(term_info)
    }
    missing_cols <- setdiff(all.vars(data_terms), names(data))
    if (length(missing_cols) > 0) {
      cli_abort(
        "{.arg data} is missing column{?s} {.var {missing_cols}}.",
        call = call
      )
    }
    mf <- model.frame(
      data_terms,
      data,
      na.action = na.omit,
      xlev = obj$xlevels
    )
    y <- NULL
    if (has_y) {
      y <- model.response(mf)
      mf <- mf[-1L]
    }
    x <- mf
  }

  if (ncol(x) != num_x) {
    cli_abort(
      "The data have {ncol(x)} predictor column{?s} but the model has {num_x}.",
      call = call
    )
  }
  x <- as.data.frame(x)
  names(x) <- obj$predictors
  list(x = x, y = y, y_name = y_name, weights = weights, terms = term_info)
}

c50_party_data_default <- function(obj, data, call) {
  y <- NULL
  weights <- NULL
  if (is.null(data)) {
    # The call does not have an environment. The caller's frame is not used
    # since it can have its own `x` (as `plot.C5.0()` does).
    env <- globalenv()
    x <- c50_training_data(eval(obj$call$x, env), call)
    y <- c50_training_data(eval(obj$call$y, env), call)
    if (!is.null(obj$call$weights)) {
      weights <- c50_training_data(eval(obj$call$weights, env), call)
    }
    x <- as.data.frame(x, stringsAsFactors = FALSE)
    if (ncol(x) != length(obj$predictors)) {
      cli_abort(
        "The data have {ncol(x)} predictor column{?s} but the model has
         {length(obj$predictors)}.",
        call = call
      )
    }
    names(x) <- obj$predictors
  } else {
    missing_cols <- setdiff(obj$predictors, names(data))
    if (length(missing_cols) > 0) {
      cli_abort(
        "{.arg data} is missing column{?s} {.var {missing_cols}}.",
        call = call
      )
    }
    x <- as.data.frame(data)[obj$predictors]
  }

  # Built from symbols so that names that are not syntactic can be used
  rhs <- Reduce(
    function(lhs, term) call("+", lhs, term),
    lapply(obj$predictors, as.name)
  )
  fn <- as.formula(call("~", quote(y), rhs), env = globalenv())
  list(x = x, y = y, y_name = "y", weights = weights, terms = terms(fn))
}

# `expr` gets part of the training set by evaluating the model call again
c50_training_data <- function(expr, call) {
  res <- rlang::try_fetch(expr, error = function(cnd) {
    cli_abort(
      c(
        "The training set could not be found.",
        "i" = "Use the {.arg data} argument to supply the data."
      ),
      parent = cnd,
      call = call
    )
  })
  if (is.null(res)) {
    cli_abort(
      c(
        "The training set could not be found.",
        "i" = "Use the {.arg data} argument to supply the data."
      ),
      call = call
    )
  }
  res
}
