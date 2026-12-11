context("Example: Potatoes Blogpost")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's examples/ folder.

test_that("EquivalenceBayesianOneSampleTTest (analysis 3) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("..", "..", "examples", "Potatoes Blogpost.jasp")
  opts <- jaspSyntax::readAnalysisOptionsFromJaspFile(jaspFile)[[3]]$options
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # runAnalysis prepares and encodes the saved options and data through the native bridge.
  set.seed(1)
  results <- jaspTools::runAnalysis("EquivalenceBayesianOneSampleTTest", dataset, opts)

  snapshotTableNode <- results[["results"]][["equivalenceBayesianDescriptivesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-equivalence-bayesian-descriptives")

  snapshotTableNode <- results[["results"]][["equivalenceBayesianOneTTestTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-equivalence-bayesian-one-t-test")

  snapshotTableNode <- results[["results"]][["equivalenceMassTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-equivalence-mass")

  plotName <- results[["results"]][["equivalencePriorPosteriorContainer"]][["collection"]][["equivalencePriorPosteriorContainer_Average Weight Minus the Bag"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-3_figure-1_jaspcolumn1")

})

test_that("EquivalenceBayesianOneSampleTTest (analysis 4) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("..", "..", "examples", "Potatoes Blogpost.jasp")
  opts <- jaspSyntax::readAnalysisOptionsFromJaspFile(jaspFile)[[4]]$options
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # runAnalysis prepares and encodes the saved options and data through the native bridge.
  set.seed(1)
  results <- jaspTools::runAnalysis("EquivalenceBayesianOneSampleTTest", dataset, opts)

  snapshotTableNode <- results[["results"]][["equivalenceBayesianDescriptivesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-equivalence-bayesian-descriptives")

  snapshotTableNode <- results[["results"]][["equivalenceBayesianOneTTestTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-equivalence-bayesian-one-t-test")

  snapshotTableNode <- results[["results"]][["equivalenceMassTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-equivalence-mass")

  plotName <- results[["results"]][["equivalencePriorPosteriorContainer"]][["collection"]][["equivalencePriorPosteriorContainer_Average Weight Minus the Bag"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-4_figure-1_jaspcolumn1")

})

