
# -------------------------------------------------------------------------
# ClusterStories Function
# Function to create descriptions for a set of cluster solutions
# BHC
# Updated: 2025-10-06
# -------------------------------------------------------------------------


createClusterDescriptions <- function(descr_clusterData, descr_clusterSolutions, descr_dataColumns)
{
  # Takes in the following parameters:
  #   - descr_clusterData <- clusterData
  #   - descr_clusterSolutions <- clusterSolutions
  #   - descr_dataColumns <- dataColumns

  # Set number variables in [descr_clusterData]
  tmp_numVariables <- length(descr_dataColumns)

  # Create a description for each solution
  for(tmp_clustSolution in descr_clusterSolutions)
  {
    # tmp_clustSolution = descr_clusterSolutions[1] # DELETE

    print(paste0("Generating cluster descriptions for solution [", tmp_clustSolution,"]"))

    # Iterate over each group in the current solution
    for(tmp_currentCluster in 1:length(table(descr_clusterData[, tmp_clustSolution])) )
    {
      # Initialize storage for current cluster ID within current cluster solution
      tmp_clusterProportions <- as.data.frame(matrix(, 1, 6)) # Cluster size and proportion
      names(tmp_clusterProportions) <- c("Cluster Number", "Total Number of Clusters", "Number of Observations", "Proportion", "Original ID", "Cluster Solution Name")
      tmp_clusterVarDescriptions <- as.data.frame(matrix(, tmp_numVariables, 7)) # Cluster variables description (rows: num variables, cols: 5 metrics)
      names(tmp_clusterVarDescriptions) <- c("Variable", "Mean", "Mean Diff", "Std Mean Diff", "Pooled Std Dev", "Out-Cluster Mean", "InClusterStdDev")

      ## Fill in description
      tmp_currentClusterTable <- table(descr_clusterData[, tmp_clustSolution])
      # Current Cluster Number
      tmp_clusterProportions[1,1] <- tmp_currentCluster
      # Total Number of Clusters
      tmp_clusterProportions[1,2] <- length(tmp_currentClusterTable)
      # Number of Observations
      tmp_clusterProportions[1,3] <- tmp_currentClusterTable[tmp_currentCluster]
      # Proportion
      tmp_clusterProportions[1,4] <- tmp_currentClusterTable[tmp_currentCluster] / sum(tmp_currentClusterTable)
      # Original cluster number/name
      tmp_clusterProportions[1,5] <- names(tmp_currentClusterTable)[tmp_currentCluster]
      # Original cluster solution name
      tmp_clusterProportions[1,6] <- tmp_clustSolution


      # Pull out variables in [descr_dataColumns] for current cluster ID within the current cluster solution
      tmp_inClusterStdDiffData <- descr_clusterData[which(descr_clusterData[,tmp_clustSolution] == tmp_clusterProportions[1,5]), ] %>% select(all_of(descr_dataColumns))
      tmp_outClusterStdDiffData <- descr_clusterData[which(descr_clusterData[,tmp_clustSolution] != tmp_clusterProportions[1,5]), ] %>% select(all_of(descr_dataColumns))

      # Variable
      tmp_clusterVarDescriptions[,1] <- descr_dataColumns # Variable names passed by user

      # In-Cluster Means
      tmp_clusterVarDescriptions[,2] <- sapply( # Vector of means for each variable in in-cluster data
        tmp_inClusterStdDiffData, FUN = function(x) {mean(x, na.rm = T)}
      )

      # In-/Out-Cluster Mean Diffs
      tmp_clusterVarDescriptions[,3] <- tmp_clusterVarDescriptions[,2] -
        sapply( # Vector of means for each variable in out-cluster data
          tmp_outClusterStdDiffData, FUN = function(x) {mean(x, na.rm = T)}
        )

      # Calculate In-/Out-Cluster Pooled Variance
      # NOTE: Only ever two 'samples' because we are looking at in-/out-cluster groups
      # NOTE: Pooled variance is ( (n_1-1)*var_1 + (n_2-1)*var_2 ) / (n_1 + n_2 - 2) <https://en.wikipedia.org/wiki/Pooled_variance>
      # Effect sizes: <https://en.wikipedia.org/wiki/Effect_size#Cohen.27s_d>

      if(dim(tmp_inClusterStdDiffData)[1] > 1 & dim(tmp_outClusterStdDiffData)[1] > 1)
      {
        tmp_currentPooledVariance <- (
          ( (dim(tmp_inClusterStdDiffData)[1]  - 1) * sapply(tmp_inClusterStdDiffData,  FUN = function(x) {var(x, na.rm = T)}) ) +
          ( (dim(tmp_outClusterStdDiffData)[1] - 1) * sapply(tmp_outClusterStdDiffData, FUN = function(x) {var(x, na.rm = T)}) )
        ) / (
          dim(tmp_inClusterStdDiffData)[1] + dim(tmp_outClusterStdDiffData)[1] - 2
        )
      } else # Else, at least one of the in-/out-cluster datasets has 1 observation
      {
        if(dim(tmp_inClusterStdDiffData)[1] == 1)
        {
          tmp_currentPooledVariance <- (
            rep(0, dim(tmp_inClusterStdDiffData)[2]) +
            ( (dim(tmp_outClusterStdDiffData)[1] - 1) * sapply(tmp_outClusterStdDiffData, FUN = function(x) {var(x, na.rm = T)}) )
          ) / (
            dim(tmp_inClusterStdDiffData)[1] + dim(tmp_outClusterStdDiffData)[1] - 2
          )
        }

        if(dim(tmp_outClusterStdDiffData)[1] == 1)
        {
          tmp_currentPooledVariance <- (
            ( (dim(tmp_inClusterStdDiffData)[1]  - 1) * sapply(tmp_inClusterStdDiffData,  FUN = function(x) {var(x, na.rm = T)}) ) +
            ( rep(0, dim(tmp_outClusterStdDiffData)[2]) )
          ) / (
            dim(tmp_inClusterStdDiffData)[1] + dim(tmp_outClusterStdDiffData)[1] - 2
          )
        }
      }

      # In-/Out-Cluster Std Mean Diffs
      tmp_clusterVarDescriptions[,4] <- tmp_clusterVarDescriptions[,3] / sqrt(tmp_currentPooledVariance)

      # Pooled Variance
      tmp_clusterVarDescriptions[,5] <- sqrt(tmp_currentPooledVariance)

      # In-/Out-Cluster Mean Diffs
      tmp_clusterVarDescriptions[,6] <- sapply( # Vector of means for each variable in out-cluster data
          tmp_outClusterStdDiffData, FUN = function(x) {mean(x, na.rm = T)}
        )

      # In-Cluster Standard Deviations
      tmp_clusterVarDescriptions[,7] <- sapply( # Vector of std devs for each variable in in-cluster data
        tmp_inClusterStdDiffData, FUN = function(x) {sd(x, na.rm = T)}
      )

      # Sort by strength of standard mean differences
      tmp_clusterVarDescriptions <- tmp_clusterVarDescriptions[order(tmp_clusterVarDescriptions[,"Std Mean Diff"], decreasing =  T), ]


      # If first cluster in solution, create list, else append
      if(tmp_currentCluster == 1)
      {
        # Create storage list
        tmp_singleClusterDescriptionStorage = list(
          list(
            tmp_clusterProportions,
            tmp_clusterVarDescriptions
          )
        )
      } else
      {
        tmp_singleClusterDescriptionStorage[tmp_currentCluster] = list(
          list(
            tmp_clusterProportions,
            tmp_clusterVarDescriptions
          )
        )
      }
    } # End loop over clusters within current solution #

    # All descriptions for the current clustering solution are now complete
    # If working on the first clustering solution, initialize the overall storage list
    if(tmp_clustSolution == descr_clusterSolutions[1])
    {
      tmp_solutionDescriptionIndex <- 1

      tmp_clusterDescriptionsStorage <- list(tmp_singleClusterDescriptionStorage)

    } else # Else if creating the second or latter solution, add to the storage list
    {
      tmp_solutionDescriptionIndex <- tmp_solutionDescriptionIndex + 1

      tmp_clusterDescriptionsStorage[tmp_solutionDescriptionIndex] <- list(tmp_singleClusterDescriptionStorage)
    }

  } # End loop over each solution to create descriptions

  return(tmp_clusterDescriptionsStorage)

} ## END CLUSTER DESCRIPTION CREATION FUNCTION ##
