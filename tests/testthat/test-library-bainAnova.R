context("Library: bainAnova")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("BainAnovaBayesian results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "bainAnova.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspBain::BainAnovaBayesian(
          data = NULL,
          version = "0.96.3",
          bayesFactorMatrix = TRUE,
          bayesFactorPlot = TRUE,
          dependent = ~ postnumb,
          descriptives = TRUE,
          descriptivesPlot = TRUE,
          fixedFactors = ~ site,
          model = "site1=site2=site3=site4=site5
site3<site4<site1<site5<site2",
          seed = 900))

  table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_bayesFactorMatrix"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(1, 1.58689232130765e-13, "H1", 6301624795663.32, 1, "H2"))

  plotName <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesPlots"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_descriptives-plot")

  table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(60, 26.8299066659707, 29.6666666666667, 11.4265030412376, 1.44735312642066,
     32.5034266673626, "site1", 55, 36.018918993238, 38.9818181818182,
     12.9907244816801, 1.51171103752476, 41.9447173703984, "site2",
     64, 20.4408189400293, 23.1875, 11.3611353669163, 1.40139363867712,
     25.9341810599707, "site3", 43, 21.9746619169075, 25.3255813953488,
     8.94086639626362, 1.70968421097174, 28.6765008737902, "site4",
     18, 26.5430307468571, 31.7222222222222, 8.511622196638, 2.64249318672075,
     36.9014136975874, "site5"))

  table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(1.15146657084106e-11, 1.15146657084106e-11, 1.5868923213074e-13,
     1.56531988345854e-13, 1.57835309007571e-13, "H1", 184.835501844539,
     72.5611029418947, 0.999999999999841, 0.986405859074717, 0.994618896873291,
     "H2", "", "", "", 0.0135941409251264, "", "Hu", "", 0.39257124425655,
     "", "", 0.00538110312655109, "Hc"))

  plotName <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_posteriorProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_posterior-probabilities")

  table <- results[["results"]][["legendTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("site1=site2=site3=site4=site5", "H1", "site3&lt;site4&lt;site1&lt;site5&lt;site2",
     "H2"))

})

