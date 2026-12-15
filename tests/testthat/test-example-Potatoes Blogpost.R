context("Example: Potatoes Blogpost")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's examples/ folder.

expectPotatoesEquivalenceSnapshot <- function(table, name, outsideError, nonoverlapBF) {
  # Both cells divide by the small outside posterior mass. The macOS error
  # ratios bound the relative Bayes-factor differences by 1.15e-6.
  expect_lte(abs(table[["data"]][[2L]][["error"]] / outsideError - 1), 1.2e-6)
  expect_lte(abs(table[["data"]][[3L]][["bf"]] / nonoverlapBF - 1), 1.2e-6)
  table[["data"]][[2L]][["error"]] <- outsideError
  table[["data"]][[3L]][["bf"]] <- nonoverlapBF
  jaspTools::expect_snapshot_table(table, name)
}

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
  expectPotatoesEquivalenceSnapshot(snapshotTableNode, "analysis-3-equivalence-bayesian-one-t-test",
                                   outsideError = 269.0027777727791, nonoverlapBF = 33700356.49515562)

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
  expectPotatoesEquivalenceSnapshot(snapshotTableNode, "analysis-4-equivalence-bayesian-one-t-test",
                                   outsideError = 269.13326170267277, nonoverlapBF = 33754931.19681292)

  snapshotTableNode <- results[["results"]][["equivalenceMassTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-equivalence-mass")

  plotName <- results[["results"]][["equivalencePriorPosteriorContainer"]][["collection"]][["equivalencePriorPosteriorContainer_Average Weight Minus the Bag"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-4_figure-1_jaspcolumn1")

})

