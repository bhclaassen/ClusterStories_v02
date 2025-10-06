
# -------------------------------------------------------------------------
# ClusterStories Function
# Function to find cluster fit metrics
# BHC
# Updated: 2025-10-06
# -------------------------------------------------------------------------

fitClusterMetrics <- function(fit_clusterData, fit_clusterSolutionsToFitMetricsOn, fit_clusterDistances, fit_clusterFitMetrics = c("within.cluster.ss", "avg.silwidth", "ch", "wb.ratio"))
{
  # Takes in the following parameters:
    # - fit_clusterData <- clusterData
    # - fit_clusterSolutionsToFitMetricsOn <- clusterSolutionsToFitMetricsOn
    # - fit_clusterDistances <- clusterDistances
    # - fit_clusterFitMetrics <- clusterFitMetrics

  require(tidyverse)
  require(fpc) # For 'cluster.stats' command

  tmp_numClustSolutions <- length(fit_clusterSolutionsToFitMetricsOn)

  # Set fit metrics
  # Defaults:
  # "within.cluster.ss" # Within-cluster sum of squares
  # "avg.silwidth" # Average silhouette width
  # "ch" # Calinski-Harabasz index
  # "wb.ratio" # Within/between SSE ratio

  # Check that each given cluster metric is valid if not using defaults
  if(
    !all(
      fit_clusterFitMetrics %in% c("n", "cluster.number", "min.cluster.size", "noisen", "average.between", "average.within", "n.between", "n.within", "max.diameter", "min.separation", "within.cluster.ss", "avg.silwidth", "g2", "g3", "pearsongamma", "dunn", "dunn2", "entropy", "wb.ratio", "ch", "widestgap", "sindex", "corrected.rand", "vi")
      # c("n", "cluster.number", "cluster.size", "min.cluster.size", "noisen", "diameter", "average.distance", "median.distance", "separation", "average.toother", "separation.matrix", "ave.between.matrix", "average.between", "average.within", "n.between", "n.within", "max.diameter", "min.separation", "within.cluster.ss", "clus.avg.silwidths", "avg.silwidth", "g2", "g3", "pearsongamma", "dunn", "dunn2", "entropy", "wb.ratio", "ch", "cwidegap", "widestgap", "sindex", "corrected.rand", "vi")
    )
  )
  {
    stop(paste0("Cluster fit metrics must be scalar values from {fpc} package fcn [cluster.stats] \n -> Valid entries: n, cluster.number, min.cluster.size, noisen, average.between, average.within, n.between, n.within, max.diameter, min.separation, within.cluster.ss, avg.silwidth, g2, g3, pearsongamma, dunn, dunn2, entropy, wb.ratio, ch, widestgap, sindex, corrected.rand, vi"))
  }

  # Create cluster fit metrics storage matrix
  tmp_clustFitMetricStorage <- as.data.frame(matrix(, tmp_numClustSolutions, (length(fit_clusterFitMetrics) + 2)) ) # Storage matrix for cluster fit metrics; no metrics for 1 cluster so n-1
  names(tmp_clustFitMetricStorage) <- c("Cluster Solution", "Total Clusters"
      , fit_clusterFitMetrics
    )

  # Add cluster solution names to storage
  tmp_clustFitMetricStorage[,1] <- fit_clusterSolutionsToFitMetricsOn
  # Fill in 'Cluster Number' column with max of cluster IDs for each solution set, i.e. number of clusters in given solution excluding NAs
  tmp_clustFitMetricStorage[,2] <- sapply(fit_clusterData %>% select(all_of(fit_clusterSolutionsToFitMetricsOn)), function(x) {length(table(x))})


  # Calculate cluster metrics for each [fit_clusterSolutionsToFitMetricsOn]
  for(tmp_clustSolution in fit_clusterSolutionsToFitMetricsOn)
  {

    print(paste0("Fitting metrics for [", tmp_clustSolution, "]"))

    tmp_clustIDs <- unlist(fit_clusterData %>% select(all_of(tmp_clustSolution))) # Store cluster IDs

    # If cluster IDs are not numeric, or are not ordered from 1:(number of clusters) then the 'cluster.stats()' command will not work
    # Therefore, create a new vector of the correct format that overwrites [tmp_clustIDs]
    if(class(tmp_clustIDs) == "character"
      | !all( sort(names(table(tmp_clustIDs))) == c(1:length(table(tmp_clustIDs))) )
      # !all( sort(unique(tmp_clustIDs)) == c(1:length(unique(tmp_clustIDs))) )
      )
    {
      # Create list of unique IDs and sort them
      tmp_clustIDsList <- as.data.frame(matrix(, length(unique(tmp_clustIDs)), 3))
      names(tmp_clustIDsList) <- c("ClusterNumber", "ClusterName", "TmpClusterName")

      tmp_clustIDsList[,1] <- 1:dim(tmp_clustIDsList)[1]
      tmp_clustIDsList[,2] <- sort(unique(tmp_clustIDs))

      # Append a signifier to current IDs
      tmp_clustIDs <- paste0("tmp", tmp_clustIDs)
      tmp_clustIDsList[,3] <- paste0("tmp", tmp_clustIDsList[,2])


      # For each of the IDs, replace with a number from 1:length(unique(tmp_clustIDs))
      for(tmp_clustIDReplacement in 1:dim(tmp_clustIDsList)[1])
      {
        tmp_clustIDs[which(tmp_clustIDs == tmp_clustIDsList[tmp_clustIDReplacement, 3])] = tmp_clustIDReplacement
      }

      tmp_clustIDs <- as.numeric(tmp_clustIDs)

      # print(table(tmp_clustIDs, fit_clusterData[,tmp_clustSolution]))
    }

    tmp_clustStats <- cluster.stats(fit_clusterDistances, tmp_clustIDs) # Get cluster statistics

    tmp_numberStartingCols <- 2 # The (2) starting columns are 'ClusterSolutionName' and 'NumClusters'. This is the offset for downstream column selection

    tmp_currentSolutionRow <- which(fit_clusterSolutionsToFitMetricsOn == tmp_clustSolution) # Set row of [tmp_clustFitMetricStorage] for current cluster solution [tmp_clustSolution]

    # Confirm 'cluster.number' == tmp_clustFitMetricStorage[,2]
    if(!tmp_clustFitMetricStorage[tmp_currentSolutionRow,2] == tmp_clustStats$cluster.number)
    {
      stop("Number of clusters in solution do not match 'cluster.stats' output")
    }

    # Check if any of the calculated metrics return NULL
    for(tmp_metric in fit_clusterFitMetrics)
    {
      # print(tmp_clustStats[ tmp_metric ])
      # print(length(tmp_clustStats[ tmp_metric ]))
      # print(is.null(tmp_clustStats[ tmp_metric ]))
      # if(tmp_clustStats[ tmp_metric ])
      if(is.null(unlist(tmp_clustStats[ tmp_metric ])))
      {
        tmp_clustStats[ tmp_metric ] = "#N/A" # Must be "#N/A" to export properly to Excel
      }
    }

    # Store desired cluster metrics
    tmp_clustFitMetricStorage[tmp_currentSolutionRow, (1:length(fit_clusterFitMetrics) + tmp_numberStartingCols)] <- tmp_clustStats[ fit_clusterFitMetrics ]

    rm(tmp_clustStats)
  }

  return(tmp_clustFitMetricStorage)

} ## END FUNCTION [fitClusterMetrics] ##
