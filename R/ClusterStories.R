# R package development libraries -----------------------------------------
# library(roxygen2) # In-Line Documentation for R
# library(devtools) # Tools to Make Developing R Packages Easier
# library(testthat) # Unit Testing for R
# library(usethis)  # Automate Package and Project Setup


# Check R library name ----------------------------------------------------
# library(available)
# available::available("ClusterStories", browse = FALSE)

# -------------------------------------------------------------------------
# Multivariate Clustering v05
# BHC

# Started: 2024-03-08
# Updated: 2025-10-16
# -------------------------------------------------------------------------


# TODO --------------------------------------------------------------------
# Create structure overview

# Add single-obs description

# Confirm decimal formatting
# Change crosswalk tables to include all pairings for each solution (sum to 100% problem)

# -------------------------------------------------------------------------


# Libraries ---------------------------------------------------------------

## Uncomment the install commands below to install all necessary libraries
# install.packages('tidyverse') # For general use
# install.packages('fpc') # For clustering fit metrics
# install.packages('openxlsx') # For exporting to Excel
# install.packages('ggplot2') # For distribution plots
# install.packages('fmsb') # For radar plots

library(tidyverse) # For general use
library(fpc) # For clustering fit metrics
library(openxlsx) # For exporting to Excel
library(ggplot2) # For distribution plots
library(fmsb) # For radar plots


# Import external functions -----------------------------------------------

# Function to check if user-given colors can be used
source("R/fcn_checkUserColors.R")

# Function to add a border to a given set of cells
source("R/fcn_addTableBorder.R")

# Function to convert a column number to an Excel column letter ID
source("R/fcn_convertNumberToColumnLetter.R")

# Function to find cluster fit metrics
source("R/fcn_fitClusterMetrics.R")

# Function to create descriptions for a set of cluster solutions
source("R/fcn_createClusterDescriptions.R")

# MAIN - function to describe clusters, including calling above functions
source("R/fcn_describeClusters.R")

# -------------------------------------------------------------------------
# -------------------------------------------------------------------------

#################
## Example run ##
#################


# Load data ---------------------------------------------------------------
# save(NewYorkCityBoroughs, file = "Data/NewYorkCityBoroughsData_withClusters.Rda")
load("Data/NewYorkCityBoroughsData_withClusters.Rda")
head(NewYorkCityBoroughs)

# Run functions -----------------------------------------------------------
clusterStory <- describeClusters(
  clusterData = NewYorkCityBoroughs # Your data set
  , uniqueID = "CensusBlockGroup" # A column of unique IDs for each row/observation
  , clusterSolutions = c( # A list columns containing the group IDs
      "BoroughName"
      ,"ExampleClusteringID_k=4"
      , "ExampleClusteringID_k=5"
      , "ExampleClusteringID_k=7"
    )
  , dataColumns = c( # A list of columns containing the data to examine
    "PopulationDensity"
    , "DroveToWork_percent"
    , "BachelorsDegreeOrHigher_percent"
    , "MarriedHouseholds_percent"
    , "MedianAge"
    , "MedianHouseholdIncome"
    , "HouseholdsInPoverty_percent"
    , "FamilyHouseholdsInPoverty_percent"
    , "RepublicanVoters_percent"
    , "DemocraticVoters_percent"
    , "OtherVoters_percent"
  )
  # , includeClusterFitMetrics = TRUE
  # , clusterDistances = dist(
  #   NewYorkCityBoroughs %>% select(
  #     PopulationDensity
  #     , DroveToWork_percent
  #     , BachelorsDegreeOrHigher_percent
  #     , MarriedHouseholds_percent
  #     , MedianAge
  #     , MedianHouseholdIncome
  #     , HouseholdsInPoverty_percent
  #     , FamilyHouseholdsInPoverty_percent
  #     , RepublicanVoters_percent
  #     , DemocraticVoters_percent
  #     , OtherVoters_percent
  #   )
  # )
  , outputPath = "/Users/benclaassen/Documents/_Workshop/_CodeUtilities/Statistics/ClusterStoriesPackage/Test output"
  , includeRadarPlots = TRUE
  , plotQuietly = TRUE
)


# Examine a single observation --------------------------------------------
# clusterStory

# Examine multiple observations -------------------------------------------

# Compare a pair of cluster IDs -------------------------------------------
# Compare multiple pairs of cluster IDs -----------------------------------








# -------------------------------------------------------------------------
# -------------------------------------------------------------------------





# -------------------------------------------------------------------------
# tmpClusterDescription <- clusterStory
# setwd("/Users/benclaassen/Documents/_Workshop/_CodeUtilities/Statistics/MultivariateDescriptionsPackage/Example Data/NYC Boroughs Example/Output")
# save(tmpClusterDescription, file = "tmpClusterDescriptionObject.Rda")
# load(file = "tmpClusterDescriptionObject.Rda")


# observationID <- "360610078002"
# clusterDescriptions <- tmpClusterDescription
# # clusterSolution <- "ExampleClusteringID_2"
# clusterSolution <- "BoroughName"
#
# describeObservations <- function(clusterDescriptions, observationIDs, clusterSolution, decimalPlaces = 3)
# {
#
#   # Function returns a data.frame for each given observation detailing:
#   #   - [ObservationID]: Observation ID
#   #   - [ClusterID]: Observation cluster name
#   #   - [ClusterInfo]: Cluster number w/in each solution ("Cluster [x] of [n]")
#   #   - [Variables]: Variable names
#   #   - [ObservationValues]: Observation values
#   #   - [ClusterMean]: Mean by variable for that solution and cluster
#   #   - [ClusterStdDev]: Standard deviation by variable for that solution and cluster
#   #   - [Observation_DifferenceFromClusterMean]: Difference in observation values from the cluster mean
#   #   - [Observation_DifferenceFromClusterMean_StdDevs]: Number of standard deviations from the cluster (Difference in observation values from the cluster mean divided by std devs for that variable)
#   #   - [Observation_PercentDifferenceClusterMean]: Percent difference from cluster mean (diff/cluster mean value)
#
#
#   # Libraries -------------------------------------------------------------
#   require(tidyverse)
#
#
#   # Input checks ----------------------------------------------------------
#
#   # [clusterDescriptions]
#   #   - must be formatted like an output from the ClusterStories [describeClusters] function
#   #      - list class
#   #      - length 5
#   #      - Entry [[1]] matches 'key' format
#   #      - Entry [[2]] has an entry for each of the 6 levels
#   #      - Entry [[3]] is non-empty
#   #      - Entry [[3]] (data) must have unique ID field given in [[2]]
#   #      - Entry [[3]] (data) must have cluster solution field(s) given in [[2]]
#   #      - Entries [4,5]] are non-empty if calculated
#   #   -
#
#   # [observationIDs]
#   #   - each must be an entry in [uniqueID] column for 'Cluster data'
#
#   # [clusterSolution]
#   #   - must be a single column name in 'Cluster data'
#   #   - must be a character
#
#
#
#   # Begin observation description -----------------------------------------
#
#   # Pull unique ID from [clusterDescriptions] object
#   tmp_uniqueIDField <- clusterDescriptions[[2]][[1]][2]
#
#   # Pull observation to compare from cluster data in the [clusterDescriptions] object
#   tmp_columnsToKeep <- c(tmp_uniqueIDField, clusterSolution, clusterDescriptions[[2]][[4]][-1])
#   # tmp_obsData <- clusterDescriptions[[3]][which(clusterDescriptions[[3]][, tmp_uniqueIDField] == observationID),]
#   tmp_obsData <- clusterDescriptions[[3]] %>% filter(!!as.symbol(tmp_uniqueIDField) == observationID) %>% select(all_of(tmp_columnsToKeep))
#
#   # Set cluster number for obs
#   tmp_obsClusterID <- unlist(tmp_obsData %>% select(all_of(clusterSolution)))
#
#   # Pull cluster info for [clusterSolution] for [tmp_obsClusterID]
#   tmp_clusterSolutionOrderNumber <- which(clusterDescriptions[[2]][[3]][-1] == clusterSolution) # Set which entry in [clusterDescriptions][[4]] list is given cluster solution. This works because the order stored in [clusterDescriptions][[2]][[3]][-1] is the same as is passed to the [createClusterDescriptions] descritptions generation function
#   tmp_clusterSolutionInfo <- clusterDescriptions[[4]][[tmp_clusterSolutionOrderNumber]] # Pull info for whole cluster sol'n
#
#   # Iterate through each cluster in sol'n to get number for current cluster ID [tmp_obsClusterID]
#   for(tmp_clusters in 1:length(tmp_clusterSolutionInfo))
#   {
#     tmp_currentClusterID <- tmp_clusterSolutionInfo[[tmp_clusters]][[1]][5] # Pull 'Original ID' from current cluster information
#
#     if(tmp_currentClusterID == tmp_obsClusterID) # If cluster IDs match, pull cluster number from info
#     {
#       tmp_clusterNumber <- unlist(tmp_clusterSolutionInfo[[tmp_clusters]][[1]][1]) # Set [tmp_clusterNumber] to number of cluster in solution
#       break # Exit loop once ID is found
#     }
#   }
#
#   tmp_clusterInfo <- tmp_clusterSolutionInfo[[tmp_clusterNumber]]
#
#   # Confirm right solution is pulled
#   if(clusterSolution != unlist(tmp_clusterInfo[[1]][6]))
#   {
#     stop("[clusterDescriptions] object corrupted. Cluster solution names in improper order.")
#   }
#
#   # Fill output -----------------------------------------------------------
#
#   # Initialize output
#   tmp_obsDescription <- as.data.frame(matrix(
#     , (dim(tmp_obsData)[2] - 2) # Rows = number of variables, i.e. 2 fewer than the number of columns in [tmp_obsData]; OR data in [tmp_obsData] except ID and Cluster Number
#     , 10)) # 10 columns, see names immediately below
#   names(tmp_obsDescription) <- c("ObservationID", "ClusterID", "ClusterInfo", "Variables", "ObservationValues", "ClusterMean", "ClusterStdDev", "Observation_DifferenceFromClusterMean", "Observation_DifferenceFromClusterMean_StdDevs", "Observation_PercentDifferenceClusterMean")
#
#
#   # Set [ObservationID]
#   tmp_obsDescription$ObservationID <- observationID
#
#   # Set [ClusterID]
#   tmp_obsDescription$ClusterID <- tmp_obsClusterID
#
#   # Set [ClusterInfo]
#   tmp_obsDescription$ClusterInfo <- paste0("Cluster ", tmp_clusterInfo[[1]][1], " of ", tmp_clusterInfo[[1]][2])
#
#   # Set [Variables]
#   tmp_obsDescription$Variables <- names(tmp_obsData)[-c(1:2)]
#
#   # Set [ObservationValues]
#   tmp_obsDescription$ObservationValues <- round(unlist(tmp_obsData[1, -c(1:2)]), decimalPlaces)
#
#
#   # Pull cluster var info
#   tmp_clusterMeansAndStdDevs <- tmp_clusterInfo[[2]] %>% select(Variable, Mean, InClusterStdDev)
#   names(tmp_clusterMeansAndStdDevs)[1] <- "Variables"
#   tmp_clusterMeansAndStdDevs <- left_join(tmp_obsDescription[,4:5], tmp_clusterMeansAndStdDevs, by = "Variables") # Join cluster means to ensure that variable order is maintained
#
#   # Set [ClusterMean]
#   tmp_obsDescription$ClusterMean <- round(unlist(tmp_clusterMeansAndStdDevs$Mean), decimalPlaces)
#
#   # Set [ClusterStdDev]
#   tmp_obsDescription$ClusterStdDev <- round(unlist(tmp_clusterMeansAndStdDevs$InClusterStdDev), decimalPlaces)
#
#   # Set [Observation_DifferenceFromClusterMean]
#   tmp_obsDescription$Observation_DifferenceFromClusterMean <- round( (tmp_obsDescription$ObservationValues - tmp_obsDescription$ClusterMean), decimalPlaces)
#
#   # Set [Observation_DifferenceFromClusterMean_StdDevs]
#   tmp_obsDescription$Observation_DifferenceFromClusterMean_StdDevs <- round( (tmp_obsDescription$Observation_DifferenceFromClusterMean / tmp_obsDescription$ClusterStdDev), decimalPlaces)
#
#   # Set [Observation_PercentDifferenceClusterMean]
#   tmp_obsDescription$Observation_PercentDifferenceClusterMean <- round( (tmp_obsDescription$Observation_DifferenceFromClusterMean / tmp_obsDescription$ClusterMean), decimalPlaces)
#
#   # print.tmp_obsDescription <-
#
#   # Return observation description
#   return(tmp_obsDescription)
#
# } ## END FUNCTION [describeObservation] ##
#



