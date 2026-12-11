options <- jaspTools::analysisOptions("EquivalenceBayesianOneSampleTTest")
options$variables <- "contNormal"
options$descriptives <- TRUE
options$massPriorPosterior <- TRUE
options$priorandposterior <- TRUE
options$plotSequentialAnalysis <- TRUE
options$plotSequentialAnalysisRobustness <- TRUE

set.seed(1)
results <- jaspTools::runAnalysis("EquivalenceBayesianOneSampleTTest", "test.csv", options)

test_that("Descriptives table results match", {
  table <- results[["results"]][["equivalenceBayesianDescriptivesTable"]]
  jaspTools::expect_snapshot_table(table, "descriptives")
})

test_that("Equivalence Bayesian One Sample T-Test table results match", {
  table <- results[["results"]][["equivalenceBayesianOneTTestTable"]]
  jaspTools::expect_snapshot_table(table, "equivalence-bayesian-one-sample-t-test")
})

test_that("Prior and Posterior Mass Table results match", {
  table <- results[["results"]][["equivalenceMassTable"]]
  jaspTools::expect_snapshot_table(table, "prior-and-posterior-mass")
})
test_that("contNormal plot matches", {
  plotName <- results[["results"]][["equivalencePriorPosteriorContainer"]][["collection"]][["equivalencePriorPosteriorContainer_contNormal"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "contnormal", dir="EquivalenceBayesianOneSampleTTest")
})
