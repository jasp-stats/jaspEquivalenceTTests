options <- jaspTools::analysisOptions("EquivalenceIndependentSamplesTTest")
options$boundstype <- "cohensD"
options$variables <- "contNormal"
options$groupingVariable <- "contBinom"
options$descriptives <- TRUE
options$equivalenceboundsplot <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("EquivalenceIndependentSamplesTTest", "test.csv", options)


test_that("contNormal plot matches", {
  plotName <- results[["results"]][["equivalenceBoundsContainer"]][["collection"]][["equivalenceBoundsContainer_contNormal"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "contnormal", dir="EquivalenceIndependentSamplesTTest")
})

test_that("Equivalence Bounds table results match", {
  table <- results[["results"]][["equivalenceBoundsTable"]]
  jaspTools::expect_snapshot_table(table, "equivalence-bounds")
})

test_that("Descriptives table results match", {
  table <- results[["results"]][["equivalenceDescriptivesTable"]]
  jaspTools::expect_snapshot_table(table, "descriptives")
})

test_that("Equivalence Independent Samples T-Test table results match", {
  table <- results[["results"]][["equivalenceIndTTestTable"]]
  jaspTools::expect_snapshot_table(table, "equivalence-independent-samples-t-test")
})
