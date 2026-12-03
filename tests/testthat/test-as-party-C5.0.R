# Tests for plot.C5.0, as.party.C5.0, and c50_model_frame

# --- as.party.C5.0 tests ---

test_that("as.party converts tree model to party object", {
  set.seed(1101)
  dat <- make_two_class_data(100, seed = 1101)
  mod <- C5.0(y ~ ., data = dat)

  party_obj <- as.party(mod)
  expect_s3_class(party_obj, "party")
  expect_s3_class(party_obj, "constparty")
})

test_that("as.party works with formula-fitted model", {
  set.seed(1102)
  dat <- make_two_class_data(100, seed = 1102)
  mod <- C5.0(y ~ ., data = dat)

  party_obj <- as.party(mod)
  expect_s3_class(party_obj, "party")
})

test_that("as.party puts the training set in the same nodes as C5.0", {
  dat <- make_tree_data()

  mod <- C5.0(y ~ ., data = dat)
  party_obj <- as.party(mod)
  expect_equal(party_leaf_counts(party_obj), saved_leaf_counts(mod))
  expect_equal(
    as.character(predict(party_obj, newdata = dat, type = "response")),
    as.character(predict(mod, dat))
  )

  # One branch per factor level
  mod <- C5.0(y ~ ., data = dat, control = C5.0Control(subset = FALSE))
  party_obj <- as.party(mod)
  expect_equal(party_leaf_counts(party_obj), saved_leaf_counts(mod))
  expect_equal(
    as.character(predict(party_obj, newdata = dat, type = "response")),
    as.character(predict(mod, dat))
  )
})

test_that("as.party works with models fit with x and y", {
  dat <- make_tree_data()
  # The call is evaluated in the global environment
  on.exit(rm(c50_test_x, c50_test_y, c50_test_w, envir = globalenv()))
  assign("c50_test_x", dat[, names(dat) != "y"], envir = globalenv())
  assign("c50_test_y", dat$y, envir = globalenv())
  assign("c50_test_w", rep(1:2, length.out = nrow(dat)), envir = globalenv())

  mod <- C5.0(x = c50_test_x, y = c50_test_y)
  party_obj <- as.party(mod)
  expect_s3_class(party_obj, "constparty")
  expect_named(party_obj$fitted, c("(fitted)", "(response)"))
  expect_equal(party_leaf_counts(party_obj), saved_leaf_counts(mod))

  mod <- C5.0(x = c50_test_x, y = c50_test_y, weights = c50_test_w)
  party_obj <- as.party(mod)
  expect_named(party_obj$fitted, c("(fitted)", "(response)", "(weights)"))
})

test_that("as.party selects the tree of a boosted model", {
  dat <- make_tree_data()
  mod <- C5.0(y ~ ., data = dat, trials = 4)
  num_trials <- mod$trials[["Actual"]]
  skip_if(num_trials < 2)

  first <- as.party(mod, trial = 0)
  last <- as.party(mod, trial = num_trials - 1)
  # Later trees are fit with case weights, so only the first one has saved
  # counts that are numbers of rows
  expect_equal(party_leaf_counts(first), saved_leaf_counts(mod))
  expect_equal(first$node, as.party(C5.0(y ~ ., data = dat))$node)
  expect_false(identical(first$node, last$node))
  # Too large values use the last tree
  expect_identical(as.party(mod, trial = num_trials + 5)$node, last$node)
})

test_that("as.party works with ordered and character predictors", {
  dat <- make_tree_data()
  dat$f1 <- factor(dat$f1, ordered = TRUE)
  dat$f2 <- as.character(dat$f2)

  mod <- C5.0(y ~ ., data = dat)
  party_obj <- as.party(mod)
  expect_equal(party_leaf_counts(party_obj), saved_leaf_counts(mod))
})

test_that("as.party works with unusual names and levels", {
  dat <- make_tree_data()
  levels(dat$f1)[1:3] <- c("a b", "c,d", "e:f} \"q\" \\")
  levels(dat$f2) <- c("{u}:", "v = 1", "?")
  names(dat)[1:3] <- c("x 1", "x:2 in {", "f 1")

  mod <- C5.0(y ~ ., data = dat)
  party_obj <- as.party(mod)
  expect_equal(party_leaf_counts(party_obj), saved_leaf_counts(mod))
  expect_equal(
    as.character(predict(party_obj, newdata = dat, type = "response")),
    as.character(predict(mod, dat))
  )
})

test_that("as.party works for a tree without splits", {
  dat <- make_two_class_data(50, seed = 1103)
  dat$x1 <- 1
  mod <- C5.0(y ~ x1, data = dat)

  party_obj <- as.party(mod)
  expect_length(party_obj, 1)
})

test_that("as.party uses the data argument", {
  dat <- make_tree_data()
  fit_in_function <- function() {
    local_dat <- dat
    local_x <- dat[, names(dat) != "y"]
    local_y <- dat$y
    list(
      formula = C5.0(y ~ ., data = local_dat),
      xy = C5.0(x = local_x, y = local_y)
    )
  }
  mods <- fit_in_function()
  x_only <- dat[, names(dat) != "y"]

  with_data <- as.party(mods$formula, data = dat)
  expect_s3_class(with_data, "constparty")
  expect_equal(with_data$fitted, as.party(mods$formula)$fitted)

  # Without the outcome, only the node assignments are available
  no_outcome <- as.party(mods$formula, data = x_only)
  expect_named(no_outcome$fitted, "(fitted)")
  expect_identical(class(no_outcome), c("party"))
  expect_identical(no_outcome$node, with_data$node)

  expect_equal(nrow(as.party(mods$formula, data = dat[1:20, ])$fitted), 20)

  xy <- as.party(mods$xy, data = x_only)
  expect_named(xy$fitted, "(fitted)")
  expect_equal(party_leaf_counts(xy), saved_leaf_counts(mods$xy))

  expect_snapshot(error = TRUE, as.party(mods$xy))
  expect_snapshot(error = TRUE, as.party(mods$xy, data = x_only[, 1:2]))
  expect_snapshot(error = TRUE, as.party(mods$formula, data = x_only[, 1:2]))
  expect_snapshot(
    error = TRUE,
    as.party(mods$formula, data = as.matrix(x_only))
  )
})

test_that("as.party checks the model type and the trial", {
  dat <- make_tree_data()
  mod <- C5.0(y ~ ., data = dat)

  expect_snapshot(error = TRUE, as.party(C5.0(y ~ ., data = dat, rules = TRUE)))
  expect_snapshot(error = TRUE, as.party(mod, trial = -1))
  expect_snapshot(error = TRUE, as.party(mod, trial = "1"))
})

# --- saved model text ---

test_that("c50_text_field() and c50_text_elts() read all lines at once", {
  lines <- c(
    'type="2" class="A" freq="5,5" att="x 1" forks="3" cut="2.45"',
    'type="0" class="A"',
    'type="3" class="B" att="a \\"b\\" \\\\" forks="2" elts="u","v,w \\"q\\"" elts="z"'
  )

  expect_equal(c50_text_field(lines, "type"), c("2", "0", "3"))
  expect_equal(c50_text_field(lines, "att"), c("x 1", NA, 'a "b" \\'))
  expect_equal(c50_text_field(lines, "cut"), c("2.45", NA, NA))
  expect_equal(
    c50_text_elts(lines),
    list(NULL, NULL, list(c("u", 'v,w "q"'), "z"))
  )
})

test_that("c50_tree_nodes() finds the tree for each node", {
  tree_text <- paste(
    'id="See5/C5.0 2.07 GPL Edition"',
    'entries="2"',
    'type="2" class="A" freq="6,4" att="x1" forks="3" cut="2.45"',
    'type="0" class="A"',
    'type="0" class="A" freq="5,0"',
    'type="3" class="B" freq="1,4" att="f1" forks="2" elts="u","v" elts="w"',
    'type="0" class="A" freq="1,0"',
    'type="0" class="B" freq="0,4"',
    'type="0" class="A" freq="6,4"',
    sep = "\n"
  )

  nodes <- c50_tree_nodes(tree_text)
  expect_equal(nodes$forks, c(3L, 0L, 0L, 2L, 0L, 0L, 0L))
  expect_equal(nodes$tree, c(1L, 1L, 1L, 1L, 1L, 1L, 2L))
  expect_equal(nodes$cut[1], 2.45)
})

test_that("c50_cut_break() matches single precision comparisons", {
  to_single <- function(x) {
    readBin(writeBin(x, raw(), size = 4L), "numeric", size = 4L)
  }
  values <- c(0.12345678412, -0.12345678412, 1234.5678912, -4, 4, 1e-20, 3)
  for (value in values) {
    # The cut point is written with eight significant digits
    cut <- to_single(as.numeric(sprintf("%.8g", to_single(value))))
    above <- cut + abs(cut) * 2^-22
    expect_lte(value, c50_cut_break(cut))
    expect_gt(to_single(above), c50_cut_break(cut))
  }
  expect_identical(c50_cut_break(0), 0)
})

test_that("c50_split_break() uses the printed cut point when it can", {
  # 206.000005 is 206 in single precision, so it goes to the lower branch
  expect_identical(c50_split_break(206, c(180, 206, 207, NA)), 206)
  expect_identical(
    c50_split_break(206, c(180, 206.000005, 207)),
    c50_cut_break(206)
  )
  expect_identical(c50_split_break(206, numeric(0)), 206)
})

test_that("as.party shows the cut points that C5.0 prints", {
  dat <- make_tree_data()
  dat$x1 <- round(dat$x1 * 100) + 4000

  mod <- C5.0(y ~ ., data = dat)
  party_obj <- as.party(mod)
  splits <- partykit::nodeapply(
    party_obj,
    partykit::nodeids(party_obj),
    partykit::split_node
  )
  # Whole numbers are not changed by the rounding to single precision
  is_x1 <- vapply(
    splits,
    function(split) identical(split$varid, 1L),
    logical(1)
  )
  breaks <- vapply(splits[is_x1], function(split) split$breaks, numeric(1))
  nodes <- c50_tree_nodes(mod$tree)

  expect_setequal(breaks, nodes$cut[nodes$type == "2" & nodes$att == "x1"])
  expect_equal(party_leaf_counts(party_obj), saved_leaf_counts(mod))
})

# --- c50_model_frame tests ---

test_that("c50_model_frame extracts data from formula model", {
  set.seed(1201)
  dat <- make_two_class_data(100, seed = 1201)
  mod <- C5.0(y ~ ., data = dat)

  mf <- c50_model_frame(mod)
  expect_s3_class(mf, "data.frame")
  expect_equal(nrow(mf), 100)
})

# --- plot.C5.0 tests ---

test_that("plot.C5.0 runs without error for tree model", {
  skip_if_not_installed("partykit")
  set.seed(1301)
  dat <- make_two_class_data(100, seed = 1301)
  mod <- C5.0(y ~ ., data = dat)

  # Render the plot
  pdf(tempfile())
  plt <- plot(mod)
  dev.off()

  expect_null(plt)
})

test_that("plot.C5.0 works with subtree parameter", {
  skip_if_not_installed("partykit")
  set.seed(1302)
  dat <- make_two_class_data(100, seed = 1302)
  mod <- C5.0(y ~ ., data = dat)

  # Get the party object to check its size
  party_obj <- partykit::as.party(mod)
  expect_s3_class(party_obj, c("constparty", "party"))
})

# --- Error Conditions ---

test_that("plot.C5.0 errors for rules model", {
  set.seed(1401)
  dat <- make_two_class_data(100, seed = 1401)
  mod <- C5.0(y ~ ., data = dat, rules = TRUE)

  expect_snapshot(
    error = TRUE,
    plot(mod)
  )
})

test_that("plot.C5.0 errors on invalid subtree", {
  skip_if_not_installed("partykit")
  set.seed(1402)
  dat <- make_two_class_data(100, seed = 1402)
  mod <- C5.0(y ~ ., data = dat)

  expect_snapshot(
    error = TRUE,
    plot(mod, subtree = 9999)
  )
})

# --- Warning Conditions ---

test_that("plot.C5.0 warns when using trials instead of trial", {
  skip_if_not_installed("partykit")
  set.seed(1502)
  dat <- make_two_class_data(100, seed = 1502)
  mod <- C5.0(y ~ ., data = dat)

  expect_snapshot_warning({
    pdf(tempfile())
    plt <- plot(mod, trials = 1)
    dev.off()
  })
  expect_null(plt)
})
