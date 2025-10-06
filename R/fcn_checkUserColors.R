
# -------------------------------------------------------------------------
# ClusterStories Function
# Function to check if user-given colors can be used
# BHC
# Updated: 2025-10-06
# -------------------------------------------------------------------------

ifValidColorsCheck <- function(trialColorList)
{
  # If no colors were give, then NOT a valid list
  if(all(trialColorList == ""))
  {
    return(FALSE)
  }

  for(tmp_color in trialColorList)
  {
    # Confirm each entry in passed color vector is a single entry
    if(length(tmp_color) != 1)
    {
      print("NOTE: Given colors must be a vector of single entries")
      return(FALSE)
    }

    # Confirm each entry in passed color vector has 7 characters (#RRGGBB format)
    if(nchar(tmp_color) != 7)
    {
      print("NOTE: Each color given must be in the format '#RRGGBB'")
      return(FALSE)
    }

    # Split colors into individual characters
    tmp_colorCheck <- unlist(strsplit(tmp_color, ""))

    # Confirm that each character is valid for specifying a color
    for(tmp_colorCharacterIndex in 1:length(tmp_colorCheck))
    {
      if(tmp_colorCharacterIndex == 1)
      {
        # First character must be '#'
        if(tmp_colorCheck[tmp_colorCharacterIndex] != "#")
        {
          return(FALSE)
        }
      } else if( # Every character after the first must be 0-9 or a-f/A-F to conform to hexidecimal coding
        !(
          grepl("[0-9]", tmp_colorCheck[tmp_colorCharacterIndex]) |
          grepl("[a-f]", tmp_colorCheck[tmp_colorCharacterIndex], ignore.case = T)
        )
      )
      {
        return(FALSE)
      }
    } # End loop over each character in [tmp_colorCheck]
  } # End loop over each color

  # If no issues are encountered, return TRUE
  return(TRUE)
}
