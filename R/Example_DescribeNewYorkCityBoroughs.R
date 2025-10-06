# foo <-
# describeObservations(tmpClusterDescription, "360610078002", "BoroughName")


load("data/NewYorkCityBoroughs.rda")

head(NewYorkCityBoroughs)

clusterStory <- describeClusters(
  clusterData = NewYorkCityBoroughs # Your data set
  , uniqueID = "CensusBlockGroup" # A column of unique IDs for each row/observation
  , clusterSolutions = c( # A list columns containing the group IDs
      "ExampleClusteringID_1"
      , "ExampleClusteringID_2"
      , "ExampleClusteringID_3"
      , "BoroughName"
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
)
