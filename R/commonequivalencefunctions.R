#
# Copyright (C) 2013-2018 University of Amsterdam
#
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 2 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.

# This is a temporary fix
# TODO: remove it when R will solve this problem!
gettextf <- function(fmt, ..., domain = NULL)  {
  return(sprintf(gettext(fmt, domain = domain), ...))
}

.equivalenceGetIntervalMessage <- function(lowerbound, upperbound) {
  message <- gettextf("I ranges from %1$s to %2$s",
                      if(lowerbound == -Inf) "-\u221E" else lowerbound,
                      if(upperbound == Inf) "\u221E" else upperbound)
  message
}

.equivalencePriorandPosterior <- function(jaspResults, dataset, options, equivalenceBayesianTTestResults, ready, paired = FALSE) {

  equivalencePriorPosteriorContainer <- createJaspContainer(title = gettext("Equivalence Prior and Posterior"))
  equivalencePriorPosteriorContainer$dependOn(c("variables", "pairs", "groupingVariable", "missingValues", "mu", "priorandposterior", "priorandposteriorAdditionalInfo", .equivalenceRegionDependencies, .equivalencePriorDependencies))
  equivalencePriorPosteriorContainer$position <- 4

  jaspResults[["equivalencePriorPosteriorContainer"]] <- equivalencePriorPosteriorContainer

  if (!ready)
    return()

  if (paired) {
    variables <- options$pairs
  } else {
    variables <- options$variables
  }

  for (variable in variables) {
    if (paired) {
      variable <- paste(variable[[1L]], variable[[2L]], sep = " - ")
    }

    title = variable

    if (!is.null(equivalencePriorPosteriorContainer[[variable]]))
      next

    results <- equivalenceBayesianTTestResults[[variable]]

    equivalenceTTestPriorPosterior <- createJaspPlot(title = title, width = 480, height = 320)
    equivalencePriorPosteriorContainer[[variable]] <- equivalenceTTestPriorPosterior

    if (paired) {
      equivalenceTTestPriorPosterior$dependOn("pairs") # this could be better; by selecting only the relevant pair -- doesn't work for me: (list(pairs = unname(pairs[variable])))      #
    }
    else {
      equivalenceTTestPriorPosterior$dependOn(optionContainsValue = list("variables" = variable))
    }

    if (is.null(results$status)) {

      # Use converted options for computations (handles raw scale conversion)
      optionsForPlot <- results[["optionsConverted"]]

      # Needed variables
      delta          <- NULL
      nullInterval   <- c(-Inf, Inf)
      oneSided       <- switch(
        options[["alternative"]],
        "greater" = "right",
        "less" = "left",
        FALSE
      )
      iterations     <- 10000
      addInformation <- options[["priorandposteriorAdditionalInfo"]]
      t              <- results[["tValue"]]
      n1             <- results[["n1"]]
      n2             <- if (paired) NULL else results[["n2"]]
      r              <- optionsForPlot[["priorWidth"]]
      BF             <- results$bfEquivalence / results$bfNonequivalence

      # Make an error when BF is either 0 or inf., then no plot possible
      if (BF == 0 || BF == Inf) {
        equivalenceTTestPriorPosterior$setError(
          gettext("Currently a plot with a Bayes factor of Inf or 0 is not supported"))
        return()
      }

      xlim <- vector("numeric", 2)
      if (optionsForPlot[["effectSizeStandardized"]] == "default") {

        ci99PlusMedian <- jaspTTests::.ciPlusMedian_t(t                  = t,
                                                      n1                 = n1,
                                                      n2                 = n2,
                                                      independentSamples = !paired && !is.null(n2),
                                                      prior.location     = 0,
                                                      prior.scale        = r,
                                                      prior.df           = 1,
                                                      ci                 = .99,
                                                      oneSided           = oneSided)

        priorLower <- jaspTTests::.qShiftedT(.15, parameters = c(optionsForPlot[["informativeCauchyLocation"]],
                                                                 optionsForPlot[["informativeCauchyScale"]],
                                                                 1), oneSided = oneSided)

        priorUpper <- jaspTTests::.qShiftedT(.85, parameters = c(optionsForPlot[["informativeCauchyLocation"]],
                                                                 optionsForPlot[["informativeCauchyScale"]],
                                                                 1), oneSided = oneSided)

        # Compute 95% credible interval & median
        ci95PlusMedian <- jaspTTests::.ciPlusMedian_t(t                  = t,
                                                      n1                 = n1,
                                                      n2                 = n2,
                                                      independentSamples = !paired && !is.null(n2),
                                                      prior.location     = 0,
                                                      prior.scale        = r,
                                                      prior.df           = 1,
                                                      ci                 = .95,
                                                      oneSided           = oneSided)

        CIlow <- ci95PlusMedian[["ciLower"]]
        CIhigh <- ci95PlusMedian[["ciUpper"]]
        medianPosterior <- ci95PlusMedian[["median"]]

      } else if (optionsForPlot[["informativeStandardizedEffectSize"]] == "cauchy") {

        ci99PlusMedian <- jaspTTests::.ciPlusMedian_t(t                  = t,
                                                      n1                 = n1,
                                                      n2                 = n2,
                                                      independentSamples = !paired && !is.null(n2),
                                                      prior.location     = optionsForPlot[["informativeCauchyLocation"]],
                                                      prior.scale        = optionsForPlot[["informativeCauchyScale"]],
                                                      prior.df           = 1,
                                                      ci                 = .99,
                                                      oneSided           = oneSided)

        priorLower <- jaspTTests::.qShiftedT(.15, parameters = c(optionsForPlot[["informativeCauchyLocation"]],
                                                     optionsForPlot[["informativeCauchyScale"]],
                                                     1), oneSided = oneSided)

        priorUpper <- jaspTTests::.qShiftedT(.85, parameters = c(optionsForPlot[["informativeCauchyLocation"]],
                                                     optionsForPlot[["informativeCauchyScale"]],
                                                     1), oneSided = oneSided)

        # Compute 95% credible interval & median
        ci95PlusMedian <- jaspTTests::.ciPlusMedian_t(t                  = t,
                                          n1                 = n1,
                                          n2                 = n2,
                                          independentSamples = !paired && !is.null(n2),
                                          prior.location     = optionsForPlot[["informativeCauchyLocation"]],
                                          prior.scale        = optionsForPlot[["informativeCauchyScale"]],
                                          prior.df           = 1,
                                          ci                 = .95,
                                          oneSided           = oneSided)

        CIlow <- ci95PlusMedian[["ciLower"]]
        CIhigh <- ci95PlusMedian[["ciUpper"]]
        medianPosterior <- ci95PlusMedian[["median"]]

      } else if (optionsForPlot[["informativeStandardizedEffectSize"]] == "t") {

        ci99PlusMedian <- jaspTTests::.ciPlusMedian_t(t                  = t,
                                          n1                 = n1,
                                          n2                 = n2,
                                          independentSamples = !paired && !is.null(n2),
                                          prior.location     = optionsForPlot[["informativeTLocation"]],
                                          prior.scale        = optionsForPlot[["informativeTScale"]],
                                          prior.df           = optionsForPlot[["informativeTDf"]],
                                          ci                 = .99,
                                          oneSided           = oneSided)

        priorLower <- jaspTTests::.qShiftedT(.15, parameters = c(optionsForPlot[["informativeTLocation"]],
                                                     optionsForPlot[["informativeTScale"]],
                                                     optionsForPlot[["informativeTDf"]]),
                                 oneSided = oneSided)

        priorUpper <- jaspTTests::.qShiftedT(.85, parameters = c(optionsForPlot[["informativeTLocation"]],
                                                     optionsForPlot[["informativeTScale"]],
                                                     optionsForPlot[["informativeTDf"]]),
                                 oneSided = oneSided)

        # Compute 95% credible interval & median
        ci95PlusMedian <- jaspTTests::.ciPlusMedian_t(t                  = t,
                                          n1                 = n1,
                                          n2                 = n2,
                                          independentSamples = !paired && !is.null(n2),
                                          prior.location     = optionsForPlot[["informativeTLocation"]],
                                          prior.scale        = optionsForPlot[["informativeTScale"]],
                                          prior.df           = optionsForPlot[["informativeTDf"]],
                                          ci                 = .95,
                                          oneSided           = oneSided)

        CIlow <- ci95PlusMedian[["ciLower"]]
        CIhigh <- ci95PlusMedian[["ciUpper"]]
        medianPosterior <- ci95PlusMedian[["median"]]

      } else if (optionsForPlot[["informativeStandardizedEffectSize"]] == "normal") {

        ci99PlusMedian <- jaspTTests::.ciPlusMedian_normal(t                  = t,
                                               n1                 = n1,
                                               n2                 = n2,
                                               independentSamples = !paired && !is.null(n2),
                                               prior.mean         = optionsForPlot[["informativeNormalMean"]],
                                               prior.variance     = optionsForPlot[["informativeNormalStd"]]^2,
                                               ci                 = .99,
                                               oneSided           = oneSided)

        priorAreaSmaller0 <- pnorm(0, optionsForPlot[["informativeNormalMean"]], optionsForPlot[["informativeNormalStd"]])

        lowerp <- 0.15
        upperp <- 0.85

        priorLower <- qnorm(lowerp, optionsForPlot[["informativeNormalMean"]], optionsForPlot[["informativeNormalStd"]])
        priorUpper <- qnorm(upperp, optionsForPlot[["informativeNormalMean"]], optionsForPlot[["informativeNormalStd"]])

        # Compute 95% credible interval & median
        ci95PlusMedian <- jaspTTests::.ciPlusMedian_normal(t                  = t,
                                               n1                 = n1,
                                               n2                 = n2,
                                               independentSamples = !paired && !is.null(n2),
                                               prior.mean         = optionsForPlot[["informativeNormalMean"]],
                                               prior.variance     = optionsForPlot[["informativeNormalStd"]]^2,
                                               ci                 = .95,
                                               oneSided           = oneSided)

        CIlow <- ci95PlusMedian[["ciLower"]]
        CIhigh <- ci95PlusMedian[["ciUpper"]]
        medianPosterior <- ci95PlusMedian[["median"]]

      }

      xlim[1] <- min(-2, ci99PlusMedian[["ciLower"]], priorLower)
      xlim[2] <- max(2, ci99PlusMedian[["ciUpper"]], priorUpper)

      # For raw scale: transform to raw for pretty ticks, then back to SMD for computation
      if (options[["boundstype"]] == "raw") {

        # Select the sd value
        if (paired || is.null(n2)) {
          sd_val <- results[["sd"]]
        } else {
          sd_val <- results[["pooledSD"]]
        }

        # Transform xlim to raw scale for nice ticks
        xlim_raw <- xlim * sd_val
        xticks_raw <- pretty(xlim_raw)

        # Transform back to SMD scale for computation
        xticks <- xticks_raw / sd_val
      } else {
        xticks <- pretty(xlim)
      }

      ylim <- vector("numeric", 2)

      ylim[1] <- 0
      dmax1 <- optimize(
        f = function(x)jaspTTests::.dposterior_informative(
          x,
          t        = t,
          n1       = n1,
          n2       = n2,
          paired   = paired,
          oneSided = oneSided,
          options  = optionsForPlot),
        interval = range(xticks),
        maximum  = TRUE)$objective

      dmax2 <- optimize(
        f = function(x)jaspTTests::.dposterior_informative(
          x,
          t        = t,
          n1       = n1,
          n2       = n2,
          paired   = paired,
          oneSided = oneSided,
          options  = optionsForPlot),
        interval = range(xticks),
        maximum  = TRUE)$objective
      dmax <- max(c(dmax1, dmax2))

      # For raw scale: transform labels back to raw for display
      if (options[["boundstype"]] == "raw") {
        xlabels <- formatC(xticks * sd_val, 1, format = "f")
      } else {
        xlabels <- formatC(xticks, 1, format = "f")
      }

      # Calculate prior and posterior over the whole range
      xxx <- seq(min(xticks), max(xticks), length.out = 1000)
      priorLine <- jaspTTests::.dprior_informative(xxx,
                                       oneSided = oneSided,
                                       options  = optionsForPlot)

      posteriorLine <- jaspTTests::.dposterior_informative(xxx,
                                               t        = t,
                                               n1       = n1,
                                               n2       = n2,
                                               paired   = paired,
                                               oneSided = oneSided,
                                               options  = optionsForPlot)

      # Calculate prior and posterior over the interval range
      # Equivalence bounds
      if (optionsForPlot$lowerbound == -Inf) {
        xx <- seq(min(xticks), max(optionsForPlot$upperbound), length.out = 1000)
      } else if (optionsForPlot$upperbound == Inf) {
        xx <- seq(min(optionsForPlot$lowerbound), max(xticks), length.out = 1000)
      } else {
        xx <- seq(min(optionsForPlot$lowerbound), max(optionsForPlot$upperbound), length.out = 1000)
      }

      priorInterval <- jaspTTests::.dprior_informative(xx,
                                           oneSided = oneSided,
                                           options  = optionsForPlot)

      posteriorInterval <- jaspTTests::.dposterior_informative(xx,
                                                   t        = t,
                                                   n1       = n1,
                                                   n2       = n2,
                                                   paired   = paired,
                                                   oneSided = oneSided,
                                                   options  = optionsForPlot)

      xlim <- c(min(CIlow,range(xticks)[1]), max(range(xticks)[2], CIhigh))


      heightPriorAtZero <- jaspTTests::.dprior_informative(0, oneSided = oneSided, options = optionsForPlot)
      heightPosteriorAtZero <- jaspTTests::.dposterior_informative(0,
                                                                   t        = t,
                                                                   n1       = n1,
                                                                   n2       = n2,
                                                                   paired   = paired,
                                                                   oneSided = oneSided,
                                                                   options  = optionsForPlot)

      # Transform distribution x-coordinates, densities, CRI and median to raw scale if needed
      if (options[["boundstype"]] == "raw") {
        x_for_lines <- seq(min(xticks), max(xticks), length.out = 1000L) * sd_val
        x_for_point <- 0.0 * sd_val
        # Scale densities by 1/sd due to change of variables
        y_for_lines <- c(posteriorLine, priorLine) / sd_val
        y_for_points <- c(heightPosteriorAtZero, heightPriorAtZero) / sd_val
        CRI <- c(CIlow, CIhigh) * sd_val
        median <- medianPosterior * sd_val
      } else {
        x_for_lines <- seq(min(xticks), max(xticks), length.out = 1000L)
        x_for_point <- 0.0
        y_for_lines <- c(posteriorLine, priorLine)
        y_for_points <- c(heightPosteriorAtZero, heightPriorAtZero)
        CRI <- c(CIlow, CIhigh)
        median <- medianPosterior
      }

      dfLines <- data.frame(
        x = x_for_lines,
        y = y_for_lines,
        g = factor(rep(c(gettext("Posterior"), gettext("Prior")), each = 1000L),
                   levels = c(gettext("Posterior"), gettext("Prior"))) # 1000 is apparently a fixed number
      )

      dfPoints <- data.frame(
        x = x_for_point,
        y = y_for_points,
        g = c(gettext("Posterior"), gettext("Prior"))
      )

      if (!addInformation) {
        BF     <- NULL
        median <- NULL
        CRI    <- NULL
      }

      # X-axis label depends on scale type
      if (options[["boundstype"]] == "raw") {
        xAxisLabel <- bquote(paste(.(gettext("Mean Difference (Raw)"))))
      } else {
        xAxisLabel <- bquote(paste(.(gettext("Effect size")), ~delta))
      }

      plotPriorPosterior <- jaspGraphs::PlotPriorAndPosterior(
        dfLines,
        BF           = BF,
        CRI          = CRI,
        median       = median,
        CRItxt       = paste0(gettextf("95%% Credible Interval"), ": "),
        bfType       = "BF10",
        xName        = xAxisLabel,
        bfSubscripts = jaspGraphs::parseThis(c("BF[phantom()%in%phantom()%notin%phantom()]", "BF[phantom()%notin%phantom()%in%phantom()]")),
        pizzaTxt     = jaspGraphs::parseThis(c("data~'|'~H[phantom()%notin%phantom()]", "data~'|'~H[phantom()%in%phantom()]")))


      # Transform xx and densities for display if raw scale
      if (options[["boundstype"]] == "raw") {
        xx_display <- xx * sd_val
        priorInterval_display <- priorInterval / sd_val
        posteriorInterval_display <- posteriorInterval / sd_val
      } else {
        xx_display <- xx
        priorInterval_display <- priorInterval
        posteriorInterval_display <- posteriorInterval
      }

      if (options[["priorandposteriorAdditionalInfo"]]) {

        plotPriorPosterior$subplots[[4]] <- plotPriorPosterior$subplots[[4]] + ggplot2::geom_ribbon(
          data.frame(x = xx_display, ymin = 0, ymax = c(priorInterval_display, posteriorInterval_display), g = factor(rep(1:2, each = 1000))),
          mapping = ggplot2::aes(x = x, ymax = ymax, ymin = ymin, group = g, fill = g),
          inherit.aes = FALSE,
          alpha = .5, show.legend = FALSE) +
          ggplot2::scale_fill_manual(values = c("grey", "darkgrey"))

      } else {

        plotPriorPosterior <- plotPriorPosterior +  ggplot2::geom_ribbon(
          data.frame(x = xx_display, ymin = 0, ymax = c(priorInterval_display, posteriorInterval_display), g = factor(rep(1:2, each = 1000))),
          mapping = ggplot2::aes(x = x, ymax = ymax, ymin = ymin, group = g, fill = g),
          inherit.aes = FALSE,
          alpha = .5, show.legend = FALSE) +
          ggplot2::scale_fill_manual(values = c("grey", "darkgrey"))
      }

      if (isTryError(plotPriorPosterior)) {
        equivalenceTTestPriorPosterior$setError(.extractErrorMessage(plotPriorPosterior))
      } else {
        equivalenceTTestPriorPosterior$plotObject <- plotPriorPosterior
      }

    } else {
      # place error in plot
      equivalenceTTestPriorPosterior$setError(results$errorFootnotes)
    }
  }

  return()
}

.equivalence_bf_t <- function(t, n1, n2, independentSamples, prior.location, prior.scale, prior.df, options) {
  # BF = density in the range of the posterior / density in the range of the prior

  # Step 1: Density in the equivalence range of the prior
  prior <- metaBMA::prior("t", c(location = prior.location, scale = prior.scale, nu = prior.df), lower = if (options[["alternative"]] == "greater") 0 else -Inf, upper = if (options[["alternative"]] == "less") 0 else Inf)
  integralEquivalencePrior <- integrate(prior, lower = options$lowerbound, upper = options$upperbound)
  errorEquivalencePrior <- integralEquivalencePrior$abs.error

  integralEquivalencePrior <- integralEquivalencePrior$value
  integralNonequivalencePrior <- 1 - integralEquivalencePrior

  # Step 2: Density in the equivalence range of the posterior
  upperbound <- .equivalence_cdf_t(x                  = options$upperbound,
                                   t                  = t,
                                   n1                 = n1,
                                   n2                 = n2,
                                   independentSamples = independentSamples,
                                   prior.location     = prior.location,
                                   prior.scale        = prior.scale,
                                   prior.df           = prior.df)

  if (options$lowerbound != -Inf) {
    lowerbound <- .equivalence_cdf_t(x                  = options$lowerbound,
                                     t                  = t,
                                     n1                 = n1,
                                     n2                 = n2,
                                     independentSamples = independentSamples,
                                     prior.location     = prior.location,
                                     prior.scale        = prior.scale,
                                     prior.df           = prior.df)
    errorEquivalencePosterior <- upperbound$abs.error + lowerbound$abs.error
    integralEquivalencePosterior <- upperbound$value - lowerbound$value
  } else {
    errorEquivalencePosterior <- upperbound$abs.error
    integralEquivalencePosterior <- upperbound$value
  }



  # to prevent numerical integration error (value < error)
  if (integralEquivalencePosterior < 0) {
    integralEquivalencePosterior = 0
  }

  # Step 2b: re-standardize the posteriors for one-sided tests
  if (options$alternative == "greater") {
    integralEquivalencePosterior    <- integralEquivalencePosterior / (1 - lowerbound$value)
  } else if (options$alternative == "less") {
    integralEquivalencePosterior    <- integralEquivalencePosterior / (upperbound$value)
  }

  # Step 2c: Calculate the nonequivalence posterior
  integralNonequivalencePosterior <- 1 - integralEquivalencePosterior

  # Step 3: Calculate BF
  bfEquivalence <- integralEquivalencePosterior / integralEquivalencePrior
  bfNonequivalence <- integralNonequivalencePosterior / integralNonequivalencePrior

  return(list(bfEquivalence                   = bfEquivalence,
              bfNonequivalence                = bfNonequivalence,
              errorPrior                      = errorEquivalencePrior,
              errorPosterior                  = errorEquivalencePosterior,
              integralEquivalencePosterior    = integralEquivalencePosterior,
              integralEquivalencePrior        = integralEquivalencePrior,
              integralNonequivalencePosterior = integralNonequivalencePosterior,
              integralNonequivalencePrior     = integralNonequivalencePrior))
}

.equivalence_bf_normal <- function(t, n1, n2, independentSamples, prior.mean, prior.variance, options) {
  # BF_equivalence = density in the range of the posterior / density in the range of the prior

  # Step 1: Density in the equivalence range of the prior
  prior <- metaBMA::prior("norm", c(mean = prior.mean, sd = sqrt(prior.variance)), lower = if (options[["alternative"]] == "greater") 0 else -Inf, upper = if (options[["alternative"]] == "less") 0 else Inf)
  integralEquivalencePrior <- integrate(prior, lower = options$lowerbound, upper = options$upperbound)
  errorEquivalencePrior <- integralEquivalencePrior$abs.error

  integralEquivalencePrior <- integralEquivalencePrior$value
  integralNonequivalencePrior <- 1 - integralEquivalencePrior

  # Step 2: Density in the equivalence range of the posterior
  if (options$upperbound == Inf) {
    upperbound <- list(value = 1, abs.error = 0)
  } else {
    upperbound <- .equivalence_cdf_normal(x = options$upperbound, t, n1, n2, independentSamples,
                                          prior.mean = prior.mean, prior.variance = prior.variance)
  }

  if (options$lowerbound == -Inf) {
    lowerbound <- list(value = 0, abs.error = 0)
  } else {
    lowerbound <- .equivalence_cdf_normal(x = options$lowerbound, t, n1, n2, independentSamples,
                                          prior.mean = prior.mean, prior.variance = prior.variance)
  }


  errorEquivalencePosterior    <- upperbound$abs.error + lowerbound$abs.error
  integralEquivalencePosterior <- upperbound$value - lowerbound$value

  # to prevent numerical integration error (value < error)
  if (integralEquivalencePosterior < 0) {
    integralEquivalencePosterior = 0
  }

  # Step 2b: re-standardize the posteriors for one-sided tests
  if (options$alternative == "greater") {
    integralEquivalencePosterior    <- integralEquivalencePosterior / (1 - lowerbound$value)
  } else if (options$alternative == "less") {
    integralEquivalencePosterior    <- integralEquivalencePosterior / (upperbound$value)
  }

  # Step 2c: Calculate the nonequivalence posterior
  integralNonequivalencePosterior <- 1 - integralEquivalencePosterior

  # Step 3: Calculate BF
  bfEquivalence <- integralEquivalencePosterior / integralEquivalencePrior
  bfNonequivalence <- integralNonequivalencePosterior / integralNonequivalencePrior

  return(list(bfEquivalence                   = bfEquivalence,
              bfNonequivalence                = bfNonequivalence,
              errorPrior                      = errorEquivalencePrior,
              errorPosterior                  = errorEquivalencePosterior,
              integralEquivalencePosterior    = integralEquivalencePosterior,
              integralEquivalencePrior        = integralEquivalencePrior,
              integralNonequivalencePosterior = integralNonequivalencePosterior,
              integralNonequivalencePrior     = integralNonequivalencePrior))
}

.equivalence_cdf_normal <- function(x, t, n1, n2 = NULL, independentSamples = FALSE, prior.mean, prior.variance) {

  continue <- TRUE
  rel.tol <- .Machine$double.eps^0.25
  subdivisions <- 100L
  maxiter <- 20
  i <- 1

  # This is a trick to minimalize numerical integration error
  while(continue && i <= maxiter) {
    r <- try({
      int <- integrate(jaspTTests::.posterior_normal, lower = -Inf, upper = x, t = t, n1 = n1, n2 = n2,
                       independentSamples = independentSamples, prior.mean = prior.mean, prior.variance = prior.variance,
                       rel.tol = rel.tol, subdivisions = subdivisions)
    }, silent = TRUE)

    if (class(r) == "try-error" && grepl("maximum number of subdivisions", x = r[1])) {
      subdivisions <- 2 * subdivisions
      next
    } else if (class(r) == "try-error") {
      continue = TRUE
    } else {
      continue <- int$value < int$abs.error
    }
    rel.tol <- rel.tol * 1e-3
    i <- i + 1
  }

  if (class(r) == "try-error") {
    return(list(value = NA, abs.error = NA))
  } else {
    return(list(value = int$value, abs.error = int$abs.error))
  }
}

.equivalence_cdf_t <- function(x, t, n1, n2 = NULL, independentSamples = FALSE, prior.location, prior.scale, prior.df) {

  continue <- TRUE
  rel.tol <- .Machine$double.eps^0.25
  subdivisions <- 100L
  maxiter <- 20
  i <- 1

  # This is a trick to minimalize numerical integration error
  while(continue && i <= maxiter) {
    r <- try({
      int <- integrate(jaspTTests::.posterior_t, lower = -Inf, upper = x, t = t, n1 = n1, n2 = n2,
                       independentSamples = independentSamples, prior.location = prior.location,
                       prior.scale = prior.scale, prior.df = prior.df, rel.tol = rel.tol,
                       subdivisions = subdivisions)

    }, silent = TRUE)
    if (class(r) == "try-error" && grepl("maximum number of subdivisions", x = r[1])) {
      subdivisions <- 2 * subdivisions
      next
    } else if (class(r) == "try-error") {
      continue = TRUE
    } else {
      continue <- int$value < int$abs.error
    }
    rel.tol <- rel.tol * 1e-3
    i <- i + 1
  }

  if (class(r) == "try-error") {
    return(list(value = NA, abs.error = NA))
  } else {
    return(list(value = int$value, abs.error = int$abs.error))
  }
}

.generalEquivalenceTtestBF <- function(x = NULL, y = NULL, paired = FALSE, options) {

  tValue <- unname(t.test(x, y, paired = paired, var.equal = TRUE)$statistic)

  n1 <- as.numeric(length(x))
  n2 <- if (paired) 0 else as.numeric(length(y))

  if (options[["effectSizeStandardized"]] == "default") {

    bfObject <- .equivalence_bf_t(t                  = tValue,
                                  n1                 = n1,
                                  n2                 = n2,
                                  independentSamples = !paired && !is.null(y),
                                  prior.location     = 0,
                                  prior.scale        = options[["priorWidth"]],
                                  prior.df           = 1,
                                  options            = options)

  } else if (options[["informativeStandardizedEffectSize"]] == "cauchy") {

    bfObject <- .equivalence_bf_t(t                  = tValue,
                                  n1                 = n1,
                                  n2                 = n2,
                                  independentSamples = !paired && !is.null(y),
                                  prior.location     = options[["informativeCauchyLocation"]],
                                  prior.scale        = options[["informativeCauchyScale"]],
                                  prior.df           = 1,
                                  options            = options)

  } else if (options[["informativeStandardizedEffectSize"]] == "t") {

    bfObject <- .equivalence_bf_t(t                  = tValue,
                                  n1                 = n1,
                                  n2                 = n2,
                                  independentSamples = !paired && !is.null(y),
                                  prior.location     = options[["informativeTLocation"]],
                                  prior.scale        = options[["informativeTScale"]],
                                  prior.df           = options[["informativeTDf"]],
                                  options            = options)

  } else if (options[["informativeStandardizedEffectSize"]] == "normal") {

    bfObject <- .equivalence_bf_normal(t                  = tValue,
                                       n1                 = n1,
                                       n2                 = n2,
                                       independentSamples = !paired && !is.null(y),
                                       prior.mean         = options[["informativeNormalMean"]],
                                       prior.variance     = options[["informativeNormalStd"]]^2,
                                       options            = options)

  }

  # if no error  else error
  return(list(bfEquivalence                   = bfObject$bfEquivalence,
              bfNonequivalence                = bfObject$bfNonequivalence,
              errorPrior                      = bfObject$errorPrior,
              errorPosterior                  = bfObject$errorPosterior,
              tValue                          = tValue,
              n1                              = n1,
              n2                              = n2,
              errorBfI1                       = bfObject$errorBfI1,
              errorBfnI1                      = bfObject$errorBfnI1,
              errorBfnII                      = bfObject$errorBfInI,
              errorBfInI                      = bfObject$errorBfInI,
              integralEquivalencePrior        = bfObject$integralEquivalencePrior,
              integralEquivalencePosterior    = bfObject$integralEquivalencePosterior,
              integralNonequivalencePrior     = bfObject$integralNonequivalencePrior,
              integralNonequivalencePosterior = bfObject$integralNonequivalencePosterior))
}

.equivalencePlotSequentialAnalysis <- function(jaspResults, dataset, options, equivalenceBayesianTTestResults, ready, paired = FALSE) {

  equivalenceSequentialContainer <- createJaspContainer(title = gettext("Equivalence Sequential Analysis"))
  equivalenceSequentialContainer$dependOn(c("variables", "pairs", "groupingVariable", "missingValues", "effectSizeStandardized", "plotSequentialAnalysis", "plotSequentialAnalysisRobustness", .equivalenceRegionDependencies, .equivalencePriorDependencies))
  equivalenceSequentialContainer$position <- 5

  jaspResults[["equivalenceSequentialContainer"]] <- equivalenceSequentialContainer

  if (!ready)
    return()

  grouping <- options[["groupingVariable"]]
  if (identical(grouping, ""))
      grouping <- NULL

  hasGrouping <- !is.null(grouping)
  if (hasGrouping) {
    levels <- levels(dataset[[grouping]])
    g1 <- levels[1]
    g2 <- levels[2]
    idxG1 <- dataset[[grouping]] == g1
    idxG2 <- dataset[[grouping]] == g2
   } else {
    g1 <- NULL
    g2 <- NULL
    group2 <- NULL
    subDataSet <- NULL
   }

  if (paired) {
    variables <- options$pairs
  } else {
    variables <- options$variables
  }

  for (variable in variables) {

    if (paired) {
      title <- paste(variable[[1L]], variable[[2L]], sep = " - ")

      subDataSet <- dataset[, c(variable[[1L]], variable[[2L]])]
      subDataSet <- subDataSet[complete.cases(subDataSet), ]

      group1 <- subDataSet[[1L]]
      group2 <- subDataSet[[2L]]
      var <- variable
      variable <- title
    } else {
      title <- variable
      idxC <- !is.na(dataset[[variable]])

      if (hasGrouping) {
        group1 <- dataset[idxG1 & idxC, variable]
        group2 <- dataset[idxG2 & idxC, variable]
        subDataSet <- dataset[idxC, c(variable, grouping)]
      } else {
        # group 1 is empty [numeric(0)]
        group1 <- dataset[idxC, variable]
        group1 <- group1 - options$mu
      }
    }

    if (!is.null(equivalenceSequentialContainer[[variable]]))
      next

    results <- equivalenceBayesianTTestResults[[variable]]

    equivalenceTTestSequential <- createJaspPlot(title = title, width = 480, height = 320)
    equivalenceSequentialContainer[[variable]] <- equivalenceTTestSequential

    if (paired) {
      equivalenceTTestSequential$dependOn("pairs")   # optionContainsValue = list(pairs = unname(options$pairs[p1])))
    } else {
      equivalenceTTestSequential$dependOn(optionContainsValue = list("variables" = variable))
    }

    if (is.null(results$status)) {

      # Use converted options for computations (handles raw scale conversion)
      optionsForPlot <- results[["optionsConverted"]]

      if (options[["effectSizeStandardized"]] == "informative") {
        equivalenceTTestSequential$setError(gettext("Sequential analysis robustness check plot currently not supported for informed priors."))
        next
      }

      if (options[["effectSizeStandardized"]] == "raw") {
        equivalenceTTestSequential$setError(gettext("Sequential analysis robustness check plot currently not supported for raw scale priors."))
        next
      }

      # Make an error when BF is either 0 or inf., then no plot possible
      BF <- results$bfEquivalence / results$bfNonequivalence
      if (BF == 0 || BF == Inf) {
        equivalenceTTestSequential$setError(
          gettext("Currently a plot with a Bayes factor of Inf or 0 is not supported"))
        return()
      }

      obj <- try(.plotEquivalenceSequentialBF.ttest(
        x                   = group1,
        y                   = group2,
        oneSided            = oneSided,
        r                   = optionsForPlot$priorWidth,
        paired              = paired,
        plotDifferentPriors = options[["plotSequentialAnalysisRobustness"]],
        subDataSet          = subDataSet,
        level1              = g1,
        level2              = g2,
        nullInterval        = c(optionsForPlot$lowerbound, optionsForPlot$upperbound),
        options             = optionsForPlot))

      if (isTryError(obj)) {
        equivalenceTTestSequential$setError(.extractErrorMessage(obj))
      } else {
        equivalenceTTestSequential$plotObject <- obj
      }
    } else {
      # place error in plot
      equivalenceTTestSequential$setError(results$errorFootnotes)
    }
  }
}

# changed this function
.plotEquivalenceSequentialBF.ttest <- function(x = NULL, y = NULL, paired = FALSE, BF10post, formula = NULL, data = NULL, r = 1, oneSided = FALSE,
  plotDifferentPriors = FALSE, BFH1H0 = TRUE, dontPlotData = FALSE, level1 = NULL, level2 = NULL,
  subDataSet = NULL, nullInterval = c(-Inf, Inf), options) {
  if (is.null(y) || paired) {
    BF10  <- vector("numeric", max(length(x), length(y)))
    BF10w <- vector("numeric", max(length(x), length(y)))
    BF10u <- vector("numeric", max(length(x), length(y)))

    idData <- 1

    if (is.null(y)) {
      ind <- which(x == x[1])
      idData <- sum((ind + 1) - (1:(length(ind))) == 1)
    } else {
      idData <- 1
      for (i in 2:(min(c(length(x), length(y))))) {
        previous  <- c(x[i-1], y[i-1])

        if (all(c(x[i], y[i]) == previous)) {
          idData <- idData + 1
        } else if (x[i] == y[i]) {
          idData <- idData + 1
        } else {
          break
        }
      }
    }

    BF10[1:idData] <- 1
    BF10w[1:idData] <- 1
    BF10u[1:idData] <- 1

    if (idData < length(x)) {
      i <- idData + 1
    } else {
      i <- idData
    }

    if (idData < length(y)) {
      j <- idData + 1
    } else {
      j <- idData
    }

    k <- idData + 1

    while ((i <= length(x) | j <= length(y)) && k <= length(BF10)) {
      bfObject <- .generalEquivalenceTtestBF(x = x[1:i], y = y[1:j], paired = paired, options = options)
      bfEquivalence <- bfObject[["bfEquivalence"]]
      bfNonequivalence <- bfObject[["bfNonequivalence"]]

      BF10[k] <- bfEquivalence / bfNonequivalence
      k <- k + 1

      if (i < length(x)) {
        i <- i + 1
      }

      if (j < length(y)) {
        j <- j + 1
      }
    }

    BF10 <- BF10[is.finite(BF10)]

    if (plotDifferentPriors) {
      if (idData < length(x)) {
        i <- idData + 1
      } else {
        i <- idData
      }

      if (idData < length(y)) {
        j <- idData + 1
      } else {
        j <- idData
      }

      k <- idData + 1

      while ((i <= length(x) | j <= length(y)) && k <= length(BF10u)) {
        BF <- BayesFactor::ttestBF(x = x[1:i], y = y[1:j], paired = paired, rscale = "ultrawide", nullInterval = nullInterval)
        BF10u[k] <- BayesFactor::extractBF(BF, logbf = FALSE, onlybf = FALSE)[1, "bf"] / BayesFactor::extractBF(BF, logbf = FALSE, onlybf = FALSE)[2, "bf"]

        k <- k + 1

        if (i < length(x)) {
          i <- i + 1
        }

        if (j < length(y)) {
          j <- j + 1
        }
      }

      BF10u <- BF10u[is.finite(BF10u)]

      if (idData < length(x)) {
        i <- idData + 1
      } else {
        i <- idData
      }

      if (idData < length(y)) {
        j <- idData + 1
      } else {
        j <- idData
      }

      k <- idData + 1

      while ((i <= length(x) | j <= length(y)) && k <= length(BF10w)) {

        BF <- BayesFactor::ttestBF(x = x[1:i], y = y[1:j], paired = paired, rscale = "wide", nullInterval = nullInterval)
        BF10w[k] <- BayesFactor::extractBF(BF, logbf = FALSE, onlybf = F)[1, "bf"] / BayesFactor::extractBF(BF, logbf = FALSE, onlybf = F)[2, "bf"]

        k <- k + 1

        if (i < length(x)) {
          i <- i + 1
        }

        if (j < length(y)) {
          j <- j + 1
        }
      }

      BF10w <- BF10w[is.finite(BF10w)]
    }

  } else if (!is.null(y) && !paired) {

    idData <- 1

    xx <- numeric()
    yy <- numeric()

    BF10 <- vector("numeric", nrow(subDataSet))
    BF10w <- vector("numeric", nrow(subDataSet))
    BF10u <- vector("numeric", nrow(subDataSet))

    for (i in seq_len(nrow(subDataSet))) {
      if (subDataSet[i, 2] == level1) {
        xx <- c(xx, subDataSet[i, 1])
      } else if (subDataSet[i, 2] == level2) {
        yy <- c(yy, subDataSet[i, 1])
      }

      if (length(xx) > 1 && length(yy) > 1 && (sd(xx) > 0 || sd(yy) > 0)) {

        bfObject <- .generalEquivalenceTtestBF(x = xx, y = yy, paired = paired, options = options)
        bfEquivalence <- bfObject[["bfEquivalence"]]
        bfNonequivalence <- bfObject[["bfNonequivalence"]]

        BF10[i] <- bfEquivalence / bfNonequivalence

      } else {
        BF10[i] <- 1
      }
    }

    if (plotDifferentPriors) {
      xx <- numeric()
      yy <- numeric()

      for (i in seq_len(nrow(subDataSet))) {
        if (subDataSet[i, 2] == level1) {
          xx <- c(xx, subDataSet[i, 1])
        } else if (subDataSet[i, 2] == level2) {
          yy <- c(yy, subDataSet[i, 1])
        }

        if (length(xx) > 1 && length(yy) > 1 && (sd(xx) > 0 || sd(yy) > 0)) {
          BF <- BayesFactor::ttestBF(x = xx, y = yy, paired = paired, rscale = "ultrawide", nullInterval = nullInterval)
          BF10u[i] <- BayesFactor::extractBF(BF, logbf = FALSE, onlybf = F)[1, "bf"] / BayesFactor::extractBF(BF, logbf = FALSE, onlybf = F)[2, "bf"]
        } else {
          BF10u[i] <- 1
        }
      }

      xx <- numeric()
      yy <- numeric()

      for (i in seq_len(nrow(subDataSet))) {
        if (subDataSet[i, 2] == level1) {
          xx <- c(xx, subDataSet[i, 1])
        } else if (subDataSet[i, 2] == level2) {
          yy <- c(yy, subDataSet[i, 1])
        }

        if (length(xx) > 1 && length(yy) > 1 && (sd(xx) > 0 || sd(yy) > 0)) {
          BF <- BayesFactor::ttestBF(x = xx, y= yy, paired = paired, rscale= "wide", nullInterval = nullInterval)
          BF10w[i] <- BayesFactor::extractBF(BF, logbf = FALSE, onlybf = F)[1, "bf"] / BayesFactor::extractBF(BF, logbf = FALSE, onlybf = F)[2, "bf"]
        } else {
          BF10w[i] <- 1
        }
      }
    }
  }

  if (plotDifferentPriors) {
    dfLines <- data.frame(
      x = seq_along(BF10),
      y = c(BF10, BF10u, BF10w),
      g = factor(rep(c("user", "ultrawide", "wide"), c(length(BF10), length(BF10u), length(BF10w))),
                 levels = c("user", "wide", "ultrawide"))
    )
  } else {
    dfLines <- data.frame(
      x = seq_along(BF10),
      y = BF10
    )
  }

  BF <- BF10[length(BF10)]
  if (BFH1H0) {
    bftype <- "BF10"
  } else {
    dfLines$y <- 1 / dfLines$y
    bftype <- "BF01"
  }
  dfLines$y <- log(dfLines$y)

  plot <- jaspGraphs::PlotRobustnessSequential(
    dfLines         = dfLines,
    xName           = gettext("n"),
    yName           = "BF[phantom()%in%phantom()%notin%phantom()]",
    BF              = BF,
    bfType          = bftype,
    hypothesis      = "equal",
    evidenceLeveltxt = FALSE,
    arrowLabel      = jaspGraphs::parseThis(c("H[phantom()%notin%phantom()]", "H[phantom()%in%phantom()]")),
    bfSubscripts    = jaspGraphs::parseThis(c("BF[phantom()%in%phantom()%notin%phantom()]",
                                              "BF[phantom()%notin%phantom()%in%phantom()]")),
    pizzaTxt        = jaspGraphs::parseThis(c("data~'|'~H[phantom()%notin%phantom()]", "data~'|'~H[phantom()%in%phantom()]")))

  return(plot)
}

.ttestBayesianGetErrorsPerVariable <- function(dataset, options, analysis) {

  errors <- list()
  if (analysis == "independent") {

    dependents <- unlist(options[["variables"]])
    grouping   <- options[["groupingVariable"]]

    # analysis breaking errors
    if (grouping != "") {
      .hasErrors(dataset, "run", type = 'factorLevels',
                 factorLevels.target = grouping, factorLevels.amount = '!= 2',
                 exitAnalysisIfErrors = TRUE)
    } else {
      grouping <- NULL
    }

    for (var in dependents) {

      errors[[var]] <- .hasErrors(dataset, message = 'short',
                                  type = c('infinity','observations','variance'),
                                  all.target = var, observations.amount = "< 2",
                                  all.grouping = grouping)
    }



  } else if (analysis == "one-sample") {

    dependents <- unlist(options[["variables"]])
    for (var in dependents) {
      errors[[var]] <- .hasErrors(dataset, message = 'short',
                                  type = c('infinity','observations','variance'),
                                  all.target = var, observations.amount = "< 2")
    }

  } else {

    nms <- sapply(options[["pairs"]], paste, collapse = " - ")
    for (i in seq_along(options[["pairs"]])) {
      pair <- options[["pairs"]][[i]]
      var <- nms[i]

      if (pair[[1L]] == "" || pair[[2L]] == "") {

        errors[[var]] <- list(message = gettext("Please provide another variable."))

      } else if (identical(pair[[1L]], pair[[2L]])) {

        errors[[var]] <- list(message = gettextf("Variables %1$s and %2$s are the same!",
                                                 pair[[1L]], pair[[2L]]))

      } else {

        errors[[var]] <- .hasErrors(dataset, message = 'short',
                                    type = c('infinity','observations','variance'),
                                    all.target = c(pair[[1L]],pair[[2L]]), observations.amount = "< 2")
      }
    }
  }
  return(errors)
}

.ttestReadData <- function(dataset, options, type) {

  grouping <- options[["groupingVariable"]]
  if (type == "independent" && grouping != "" && !is.null(dataset[[grouping]]))
    dataset <- dataset[!is.na(dataset[[grouping]]), , drop = FALSE]

  if (options[["missingValues"]] == "excludeListwise") {

    if (type %in% c("one-sample", "independent"))
      exclude <- unlist(options[["dependent"]])
    else if (type == "paired") {
      exclude <- unlist(options[["pairs"]])
      exclude <- exclude[exclude != ""]
    }

    return(jaspBase::excludeNaListwise(dataset, exclude))
  }

  return(dataset)

}

.ttestCheckErrors <- function(dataset, options, type) {
  if(type == "paired")
    for (pair in options$pairs) {
      if(pair[[1]] == "" || pair[[2]] == "")
        next
      p1 <- pair[[1]]
      p2 <- pair[[2]]
      if(is.null(p1) || is.null(p2))
        return()
      datasetErrorCheck <- data.frame(dataset[[p1]] - dataset[[p2]])
      colnames(datasetErrorCheck) <- paste0("Difference between ", p1, " and ", p2)
      .hasErrors(datasetErrorCheck,
                 type = "variance",
                 exitAnalysisIfErrors = TRUE)
    }
  else if(type == "independent") {
    if (length(options$variables) != 0 && options$groupingVariable != '')
      .hasErrors(dataset,
                 type = 'factorLevels',
                 factorLevels.target  = options$groupingVariable,
                 factorLevels.amount  = '!= 2',
                 exitAnalysisIfErrors = TRUE)
  }
}

.equivalenceBayesianBoundsDispatch <- function(options) {
  if(options[["alternative"]] == "twoSided"){
    if(options[['equivalenceRegion']] == "lower"){
      options$lowerbound <- -Inf
      options$upperbound <- options[["lower_max"]]
    } else if(options[['equivalenceRegion']] == "upper"){
      options$lowerbound <- options[["upper_min"]]
      options$upperbound <- Inf
    }
  }else if(options[["alternative"]] == "greater"){
    options$lowerbound <- 0    # use the lower bound the get the standardization probability
    options$upperbound <- options[["upperbound_greater"]]
  }else if(options[["alternative"]] == "less"){
    options$lowerbound <- options[["lowerbound_less"]]
    options$upperbound <- 0    # use the upper bound the get the standardization probability
  }

  return(options)
}

.equivalenceBayesianConvertRawToSMD <- function(options, sd) {

  if (options[["boundstype"]] != "raw") {
    return(options)  # No conversion needed for Cohen's d
  }

  # Convert finite bounds only
  optionsConverted <- options
  if (is.finite(options$lowerbound)) {
    optionsConverted$lowerbound <- options$lowerbound / sd
  }
  if (is.finite(options$upperbound)) {
    optionsConverted$upperbound <- options$upperbound / sd
  }

  # Convert the rawEffectSize parameters and map to informative standardized names
  optionsConverted$effectSizeStandardized <- "informative"

  if (options[["rawEffectSize"]] == "cauchy") {
    optionsConverted$informativeStandardizedEffectSize <- "cauchy"
    optionsConverted$informativeCauchyLocation         <- options[["rawCauchyLocation"]] / sd
    optionsConverted$informativeCauchyScale            <- options[["rawCauchyScale"]] / sd
  } else if (options[["rawEffectSize"]] == "normal") {
    optionsConverted$informativeStandardizedEffectSize <- "normal"
    optionsConverted$informativeNormalMean             <- options[["rawNormalMean"]] / sd
    optionsConverted$informativeNormalStd              <- options[["rawNormalStd"]] / sd
  } else if (options[["rawEffectSize"]] == "t") {
    optionsConverted$informativeStandardizedEffectSize <- "t"
    optionsConverted$informativeTLocation <- options[["rawTLocation"]] / sd
    optionsConverted$informativeTScale    <- options[["rawTScale"]] / sd
    optionsConverted$informativeTDf       <- options[["rawTDf"]]
  }

  return(optionsConverted)
}

.addEquivalenceBayesianScaleFootnotes <- function(table, options, sd_val = NULL, rowName = NULL) {

  # For Cohen's d scale: add table-level footnote
  if (options[["boundstype"]] == "cohensD") {
    message <- gettextf("I ranges from %1$s to %2$s on the Cohen's d scale",
                        ifelse(options$lowerbound == -Inf, "-\u221E", options$lowerbound),
                        ifelse(options$upperbound == Inf, "\u221E", options$upperbound))
    table$addFootnote(message)
    return()
  }

  # For raw scale: add per-variable footnotes (requires sd_val and rowName)
  if (options[["boundstype"]] == "raw") {
    # If called at table-level without per-variable data, do nothing
    if (is.null(sd_val) || is.null(rowName)) {
      return()
    }

    # Format the SMD bounds
    smd_lower <- format(options$lowerbound / sd_val, digits = 3)
    smd_upper <- format(options$upperbound / sd_val, digits = 3)

    # First footnote: interval with SMD conversion
    interval_message <- gettextf("I ranges from %1$s to %2$s on the raw scale (corresponding to [%3$s, %4$s] on the Cohen's d scale)",
                                 ifelse(options$lowerbound == -Inf, "-\u221E", options$lowerbound),
                                 ifelse(options$upperbound == Inf, "\u221E", options$upperbound),
                                 smd_lower,
                                 smd_upper)
    table$addFootnote(interval_message, rowNames = rowName)

    if (options[["rawEffectSize"]] == "cauchy") {
      smd_location <- format(options[["rawCauchyLocation"]] / sd_val, digits = 3)
      smd_scale <- format(options[["rawCauchyScale"]] / sd_val, digits = 3)
      prior_text <- gettextf("Cauchy(%1$s, %2$s)", smd_location, smd_scale)
    } else if (options[["rawEffectSize"]] == "normal") {
      smd_mean <- format(options[["rawNormalMean"]] / sd_val, digits = 3)
      smd_std <- format(options[["rawNormalStd"]] / sd_val, digits = 3)
      prior_text <- gettextf("Normal(%1$s, %2$s)", smd_mean, smd_std)
    } else if (options[["rawEffectSize"]] == "t") {
      smd_location <- format(options[["rawTLocation"]] / sd_val, digits = 3)
      smd_scale <- format(options[["rawTScale"]] / sd_val, digits = 3)
      prior_text <- gettextf("t(%1$s, %2$s, df=%3$s)",
                            smd_location,
                            smd_scale,
                            options[["rawTDf"]])
    }

    # Second footnote: prior conversion
    prior_message <- gettextf("The prior distribution on the raw scale corresponds to %s on the Cohen's d scale",
                              prior_text)
    table$addFootnote(prior_message, rowNames = rowName)
  }
}

.equivalenceRegionDependencies <- c(
  "equivalenceRegion",
  "lowerbound", "upperbound",
  "lower_max", "upper_min",
  "upperbound_greater", "lowerbound_less",
  "boundstype"
)
.equivalencePriorDependencies  <- c(
  "effectSize", "effectSizeStandardized", "defaultStandardizedEffectSize", "informativeStandardizedEffectSize", "alternative",
  "priorWidth",
  "informativeCauchyLocation", "informativeCauchyScale",
  "informativeNormalMean", "informativeNormalStd",
  "informativeTLocation", "informativeTScale", "informativeTDf",
  "rawEffectSize",
  "rawCauchyLocation", "rawCauchyScale",
  "rawNormalMean", "rawNormalStd",
  "rawTLocation", "rawTScale", "rawTDf"
)
