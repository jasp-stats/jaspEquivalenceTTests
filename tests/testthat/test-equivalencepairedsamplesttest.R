options <- jaspTools::analysisOptions("EquivalencePairedSamplesTTest")
options$boundstype <- "cohensD"
options$descriptives <- TRUE
options$equivalenceboundsplot <- TRUE
options$pairs <- list(c("contNormal", "contGamma"))
set.seed(1)
results <- jaspTools::runAnalysis("EquivalencePairedSamplesTTest", "test.csv", options)

test_that("contNormal - contGamma plot matches", {
  plotName <- results[["results"]][["equivalencePairedBoundsContainer"]][["collection"]][["equivalencePairedBoundsContainer_contNormal - contGamma"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "contnormal-contgamma", dir="EquivalencePairedSamplesTTest")
})

test_that("Equivalence Bounds table results match", {
  table <- results[["results"]][["equivalencePairedBoundsTable"]]
  jaspTools::expect_snapshot_table(table, "equivalence-bounds")
})

test_that("Descriptives table results match", {
  table <- results[["results"]][["equivalencePairedDescriptivesTable"]]
  jaspTools::expect_snapshot_table(table, "descriptives")
})

test_that("Equivalence Paired Samples T-Test table results match", {
  table <- results[["results"]][["equivalencePairedTTestTable"]]
  jaspTools::expect_snapshot_table(table, "equivalence-paired-samples-t-test")
})
