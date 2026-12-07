context("Library: bainRegression")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("BainRegressionLinearBayesian results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "bainRegression.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspBain::BainRegressionLinearBayesian(
          data = NULL,
          version = "0.96.3",
          bayesFactorMatrix = TRUE,
          bayesFactorPlot = TRUE,
          covariates = ~ prenumb + postnumb,
          dependent = ~ funumb,
          descriptives = TRUE,
          model = "prenumb = postnumb = 0
postnumb > prenumb > 0",
          seed = 100,
          standardized = TRUE))

  table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_bayesFactorMatrix"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(1, 2.17320108601156e-20, "H1", 46015069955412279296, 1, "H2"
    ))

  table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(240, -0.208514869778307, -0.0589396581503504, 0.0763152857949363,
     0.090635553477606, "prenumb", 240, 0.388717681928869, 0.526688174616913,
     0.0703944020279644, 0.664658667304956, "postnumb"))

  table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(7.49229638532819e-20, 7.49229638532819e-20, 2.17320108601156e-20,
     1.68457616274756e-20, 1.73894929963921e-20, "H1", 4.00447241487711,
     3.44758542297559, 1, 0.775158899740488, 0.800178736718133, "H2",
     "", "", "", 0.224841100259512, "", "Hu", "", 0.86093374252433,
     "", "", 0.199821263281867, "Hc"))

  plotName <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_posteriorProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_posterior-probabilities")

  table <- results[["results"]][["legendTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("prenumb = postnumb = 0", "H1", "postnumb &gt; prenumb &gt; 0",
     "H2"))

})

