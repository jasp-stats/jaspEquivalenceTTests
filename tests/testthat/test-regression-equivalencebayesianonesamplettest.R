test_that("both plot helpers translate unsupported zero and infinite Bayes-factor errors (PR258)", {
  ns <- asNamespace("jaspEquivalenceTTests")
  scope <- new.env(parent = ns)
  message <- "Currently a plot with a Bayes factor of Inf or 0 is not supported"
  scope$gettext <- function(text, ...) {
    if (identical(text, message)) paste0("LOC_", text) else gettext(text, ...)
  }
  # Plain R collectors exercise the early error paths without native results objects.
  scope$createJaspContainer <- function(...) {
    out <- new.env(parent = emptyenv())
    out$dependOn <- function(...) NULL
    out
  }
  scope$createJaspPlot <- function(...) {
    out <- new.env(parent = emptyenv())
    out$dependOn <- function(...) NULL
    out$setError <- function(message) out$error <- message
    out
  }
  helpers <- list(.equivalencePriorandPosterior = "equivalencePriorPosteriorContainer",
                  .equivalencePlotSequentialAnalysis = "equivalenceSequentialContainer")
  dataset <- data.frame(x = seq_len(8), y = seq_len(8) + 1,
                        group = factor(rep(c("A", "B"), each = 4)))
  for (helper in names(helpers)) {
    fun <- get(helper, envir = ns)
    environment(fun) <- scope
    for (design in c("oneSample", "independent", "paired")) for (bf in c(0, Inf)) {
      paired <- design == "paired"
      options <- list(variables = "x", pairs = list(list("x", "y")),
                      groupingVariable = if (design == "independent") "group" else "",
                      mu = 0, alternative = "twoSided", effectSizeStandardized = "default",
                      priorandposteriorAdditionalInfo = TRUE)
      key <- if (paired) "x - y" else "x"
      input <- stats::setNames(list(list(tValue = 1, n1 = 8, n2 = NULL,
                                        optionsConverted = list(priorWidth = 0.707),
                                        bfEquivalence = bf, bfNonequivalence = 1)), key)
      before <- list(options = options, input = input, dataset = dataset)
      result <- new.env(parent = emptyenv())
      fun(result, dataset, options, input, TRUE, paired = paired)
      expect_identical(result[[helpers[[helper]]]][[key]]$error, paste0("LOC_", message))
      expect_identical(options, before$options)
      expect_identical(input, before$input)
      expect_identical(dataset, before$dataset)
    }
    result <- new.env(parent = emptyenv())
    fun(result, dataset, options, input, FALSE, paired = paired)
    expect_null(result[[helpers[[helper]]]][[key]])
  }
})

test_that("One-sample hypothesis captions translate without changing Bayes-factor direction or errors (PR258)", {
  ns <- asNamespace("jaspEquivalenceTTests")
  scope <- new.env(parent = ns)
  scope$gettextf <- function(message, ..., domain = NULL) {
    if (identical(message, "%1$s vs. %2$s")) sprintf("LOC_%1$s | %2$s", ...)
    else gettextf(message, ..., domain = domain)
  }
  fun <- get(".equivelanceBayesianOneTTestFillTableMain", envir = ns)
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
    key <- "x"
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

test_that("prior/posterior legends and intervals translate without changing density curves on either scale (PR258)", {
  ns <- asNamespace("jaspEquivalenceTTests")
  converted <- list(effectSizeStandardized = "default", defaultStandardizedEffectSize = "cauchy",
                    priorWidth = 0.707, informativeStandardizedEffectSize = "cauchy",
                    informativeCauchyLocation = 0, informativeCauchyScale = 0.707,
                    informativeNormalMean = 0, informativeNormalStd = 0.707,
                    informativeTLocation = 0, informativeTScale = 0.707, informativeTDf = 1,
                    lowerbound = -0.05, upperbound = 0.05)
  input <- list(x = list(tValue = 1, n1 = 20, n2 = NULL, sd = 2,
                        optionsConverted = converted, bfEquivalence = 2, bfNonequivalence = 4))
  makePlot <- function(options, translate) {
    scope <- new.env(parent = ns)
    scope$gettext <- function(message, ...) {
      if (translate && message %in% c("Posterior", "Prior"))
        if (message == "Posterior") "Z_posterior" else "A_prior"
      else gettext(message, ...)
    }
    scope$gettextf <- function(message, ...) {
      if (translate && identical(message, "95%% Credible Interval")) sprintf("LOC_95%% interval", ...)
      else gettextf(message, ...)
    }
    # Plain R collectors; the returned graph is an ordinary ggplot/R6 graph.
    scope$createJaspContainer <- function(...) {
      out <- new.env(parent = emptyenv())
      out$dependOn <- function(...) NULL
      out
    }
    scope$createJaspPlot <- function(...) {
      out <- new.env(parent = emptyenv())
      out$dependOn <- function(...) NULL
      out$setError <- function(message) stop(message)
      out
    }
    fun <- get(".equivalencePriorandPosterior", envir = ns)
    environment(fun) <- scope
    result <- new.env(parent = emptyenv())
    # These three deprecations also occur in the unchanged plotting path.
    # Unexpected warnings remain visible to testthat.
    known <- c("Using `size` aesthetic for lines was deprecated in ggplot2",
               "`themeJasp()` was deprecated in jaspGraphs",
               "`aes_string()` was deprecated in ggplot2")
    withCallingHandlers(fun(result, NULL, options, input, TRUE), warning = function(warning) {
      if (any(startsWith(conditionMessage(warning), known))) invokeRestart("muffleWarning")
    })
    result$equivalencePriorPosteriorContainer$x$plotObject
  }
  before <- input
  standardCurves <- list()
  for (scale in c("cohensD", "raw")) for (information in c(FALSE, TRUE)) {
    options <- list(variables = "x", alternative = "twoSided", boundstype = scale,
                    priorandposteriorAdditionalInfo = information)
    optionsBefore <- options
    english <- makePlot(options, FALSE)
    localized <- makePlot(options, TRUE)
    mainEn <- if (information) english$subplots$mainGraph else english
    mainLoc <- if (information) localized$subplots$mainGraph else localized
    expect_identical(levels(mainLoc$data$g), c("Z_posterior", "A_prior"))
    expect_identical(mainLoc$data[c("x", "y")], mainEn$data[c("x", "y")])
    expect_identical(as.integer(mainLoc$data$g), as.integer(mainEn$data$g))
    styles <- withCallingHandlers({
      englishBuilt <- ggplot2::ggplot_build(mainEn)$data[[1L]]
      localizedBuilt <- ggplot2::ggplot_build(mainLoc)$data[[1L]]
      list(english = englishBuilt[c("group", "linetype", "colour")],
           localized = localizedBuilt[c("group", "linetype", "colour")])
    }, warning = function(warning) {
      known <- c("Using `size` aesthetic for lines was deprecated in ggplot2",
                 "`themeJasp()` was deprecated in jaspGraphs",
                 "`aes_string()` was deprecated in ggplot2")
      if (any(startsWith(conditionMessage(warning), known))) invokeRestart("muffleWarning")
    })
    expect_identical(styles$localized, styles$english)
    if (information)
      expect_match(paste(as.character(localized$subplots$CItext$data$l), collapse = " "), "LOC_95%", fixed = TRUE)
    if (scale == "cohensD") standardCurves[[as.character(information)]] <- mainEn$data
    else {
      reference <- standardCurves[[as.character(information)]]
      expect_equal(mainEn$data$x, 2 * reference$x)
      expect_equal(mainEn$data$y, reference$y / 2)
    }
    expect_identical(input, before)
    expect_identical(options, optionsBefore)
  }
})
