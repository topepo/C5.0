# Helper functions for reproducible test data

make_two_class_data <- function(n = 100, seed = 4567) {
  set.seed(seed)
  data.frame(
    y = factor(sample(c("A", "B"), n, replace = TRUE)),
    x1 = rnorm(n),
    x2 = rnorm(n),
    x3 = factor(sample(letters[1:3], n, replace = TRUE))
  )
}

make_multi_class_data <- function(n = 100, n_classes = 3, seed = 3421) {
  set.seed(seed)
  classes <- LETTERS[1:n_classes]
  data.frame(
    y = factor(sample(classes, n, replace = TRUE)),
    x1 = rnorm(n),
    x2 = rnorm(n)
  )
}

make_cost_matrix <- function(levels) {
  n <- length(levels)
  m <- matrix(1, n, n)
  m[1, 2] <- 2 # Cost of predicting class 2 when true class is 1
  dimnames(m) <- list(levels, levels)
  m
}

# Data where the outcome depends on numeric and factor predictors, so that
# the tree has both types of splits
make_tree_data <- function(n = 600, seed = 26817) {
  set.seed(seed)
  dat <- data.frame(
    x1 = round(rnorm(n), 3),
    x2 = runif(n),
    f1 = factor(sample(letters[1:6], n, replace = TRUE)),
    f2 = factor(sample(c("u", "v", "w"), n, replace = TRUE))
  )
  score <- dat$x1 + 2 * (dat$f1 %in% c("a", "b")) - 2 * (dat$f2 == "w") * dat$x2
  dat$y <- factor(ifelse(score + rnorm(n, sd = 0.3) > 0.5, "A", "B"))
  dat
}

# The number of training set rows in each terminal node of a tree, as saved
# by the C code (nodes without rows are left out)
saved_leaf_counts <- function(fit, trial = 0) {
  lines <- strsplit(fit$tree, "\n", fixed = TRUE)[[1]]
  lines <- lines[startsWith(lines, "type=")]
  nodes <- c50_tree_nodes(fit$tree)
  freq <- c50_text_field(lines, "freq")
  freq <- freq[nodes$forks == 0 & nodes$tree == trial + 1 & !is.na(freq)]
  vapply(strsplit(freq, ","), function(x) sum(as.numeric(x)), numeric(1))
}

party_leaf_counts <- function(x) {
  as.vector(table(x$fitted[["(fitted)"]]))
}
