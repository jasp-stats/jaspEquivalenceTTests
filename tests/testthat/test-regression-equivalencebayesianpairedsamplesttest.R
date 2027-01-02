test_that("Paired-samples hypothesis captions translate without changing Bayes-factor direction or errors (PR258)", {
  ns <- asNamespace("jaspEquivalenceTTests")
  scope <- new.env(parent = ns)
  scope$gettextf <- function(message, ..., domain = NULL) {
    if (identical(message, "%1$s vs. %2$s")) sprintf("LOC_%1$s | %2$s", ...)
    else gettextf(message, ..., domain = domain)
  }
  fun <- get(".equivelanceBayesianPairedTTestFillTableMain", envir = ns)
  environment(fun) <- scope
  inside <- "\u03b4 \u2208 I"
  outside <- "\u03b4 \u2209 I"
  hypothesis <- "H\u2081"
  captions <- c(sprintf("LOC_%s | %s", inside, hypothesis),
                sprintf("LOC_%s | %s", outside, hypothesis),
                sprintf("LOC_%s | %s", inside, outside))
  for (type in c("BF10", "BF01", "LogBF10")) {
    # Plain table collector; supplied values isolate presentation from fitting.
    table <- new.env(parent = emptyenv())
    table$rows <- list()
    table$addRows <- function(row, ...) table$rows[[length(table$rows) + 1L]] <- row
    table$addFootnote <- function(...) NULL
    options <- list(variables = "x", pairs = list(list("x", "y")), bayesFactorType = type,
                    boundstype = "cohensD", lowerbound = -0.1, upperbound = 0.1)
    key <- "x - y"
    input <- stats::setNames(list(list(bfEquivalence = 2, bfNonequivalence = 4,
                                      errorPrior = 0.01, errorPosterior = 0.03, sd = 2)), key)
    before <- list(options = options, input = input)
    fun(table, NULL, options, input)
    expect_length(table$rows, 3)
    expectedBF <- switch(type, BF10 = c(2, 4, 0.5), BF01 = c(0.5, 0.25, 2),
                         LogBF10 = log(c(2, 4, 0.5)))
    expectedError <- c(0.02, 0.01, 0.16)
    expectedType <- if (type == "BF01")
      c("Overlapping (all vs. inside)", "Overlapping (all vs. outside)", "Non-overlapping (outside vs. inside)")
    else c("Overlapping (inside vs. all)", "Overlapping (outside vs. all)", "Non-overlapping (inside vs. outside)")
    for (i in seq_len(3)) {
      expect_identical(table$rows[[i]]$statistic, captions[i])
      expect_identical(table$rows[[i]]$type, expectedType[i])
      expect_equal(table$rows[[i]]$bf, expectedBF[i])
      expect_equal(table$rows[[i]]$error, expectedError[i])
    }
    expect_identical(input, before$input)
    expect_identical(options, before$options)
  }
})
