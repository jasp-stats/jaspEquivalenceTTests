options <- jaspTools::analysisOptions("EquivalenceBayesianPairedSamplesTTest")
options$lowerbound <- -1.5
options$upperbound <- 0
options$descriptives <- TRUE
options$massPriorPosterior <- TRUE
options$priorandposterior <- TRUE
options$plotSequentialAnalysis <- TRUE
options$plotSequentialAnalysisRobustness <- TRUE
options$pairs <- list(c("contNormal", "contGamma"))
set.seed(1)
results <- jaspTools::runAnalysis("EquivalenceBayesianPairedSamplesTTest", "test.csv", options)

test_that("Descriptives table results match", {
  table <- results[["results"]][["equivalenceBayesianDescriptivesTable"]]
  jaspTools::expect_snapshot_table(table, "descriptives")
})

test_that("Equivalence Bayesian Paired Samples T-Test table results match", {
  table <- results[["results"]][["equivalenceBayesianPairedTTestTable"]]
  # The reported integration error differed by 7.8e-8 relative on macOS.
  jaspTools::expect_snapshot_table(table, "equivalence-bayesian-paired-samples-t-test",
                                  columns = list(error = list(rtol = 9e-8)))
})

test_that("Equivalence Mass Table results match", {
  table <- results[["results"]][["equivalenceMassPairedTTestTable"]]
  jaspTools::expect_snapshot_table(table, "equivalence-mass")
})

test_that("contNormal - contGamma plot matches", {
  plotName <- results[["results"]][["equivalencePriorPosteriorContainer"]][["collection"]][["equivalencePriorPosteriorContainer_contNormal - contGamma"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "contnormal-contgamma", dir="EquivalenceBayesianPairedSamplesTTest")
})

# The paired analysis must use the paired t statistic (an earlier version used the independent samples t).
# Reference values: BayesFactor::ttestBF(x, y, paired = TRUE, rscale = 0.707, nullInterval = c(-0.5, 0.5)), e.g.
# BF(inside vs. outside) = 2936.24 (the independent samples t gave 5094.69).
optionsPairedT <- jaspTools::analysisOptions("EquivalenceBayesianPairedSamplesTTest")
optionsPairedT$lowerbound <- -0.5
optionsPairedT$upperbound <- 0.5
optionsPairedT$massPriorPosterior <- TRUE
optionsPairedT$pairs <- list(c("contNormal", "contcor1"))
resultsPairedT <- jaspTools::runAnalysis("EquivalenceBayesianPairedSamplesTTest", "test.csv", optionsPairedT)

test_that("Paired t statistic: Bayesian paired samples table results match BayesFactor::ttestBF", {
  table <- resultsPairedT[["results"]][["equivalenceBayesianPairedTTestTable"]]
  # The reported integration error differed by 2.4e-8 relative on macOS.
  jaspTools::expect_snapshot_table(table, "paired-t-statistic-bayesian-paired-samples-results-match-bayes-factor-t-test-bf",
                                  columns = list(error = list(rtol = 3e-8)))
})

test_that("Paired t statistic: Equivalence Mass Table results match", {
  table <- resultsPairedT[["results"]][["equivalenceMassPairedTTestTable"]]
  jaspTools::expect_snapshot_table(table, "paired-t-statistic-equivalence-mass")
})
