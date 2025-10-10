# -------------------------------------------------------------------------
# ClusterStories Function
# Function to convert a column number to an Excel column letter ID
# BHC
# Updated: 2025-10-08
# -------------------------------------------------------------------------


convertNumberToColumnLetter <- function(tmp_colNum)
{

  # tmp_colNum <- 2 # DELETE
  # tmp_colNum <- 34 # AH - DELETE
  # tmp_colNum <- 1511 #  BFC - DELETE

  # Set letters list
  tmp_lettersList <- c('A','B','C','D','E','F','G','H','I','J','K','L','M','N','O','P','Q','R','S','T','U','V','W','X','Y','Z')

  # Find the number of letters in the column name
  tmp_numLettersInColumnName <- max(ceiling(log(tmp_colNum, 26)), 1) # If [tmp_colNum] == 1 then this calc returns '0' and can't find 'A' as an answer

  # Set number to be changed using the for loop below
  tmp_newColNum <- tmp_colNum

  # Initialize blank storage for output
  tmp_colLetter <- ""

  # Find each letter in the column name
  for(tmp_currentLetterPower in (tmp_numLettersInColumnName-1):0)
  {
    # tmp_currentLetterPower <- 3 # DELETE
    tmp_currentLetterNumber <- tmp_newColNum %/% 26^tmp_currentLetterPower

    tmp_colLetter <- paste0(tmp_colLetter, tmp_lettersList[tmp_currentLetterNumber])

    tmp_newColNum <- tmp_newColNum - (tmp_currentLetterNumber * 26^tmp_currentLetterPower)
  }

  # Clean up after function runs
  rm(
    tmp_lettersList
    ,tmp_numLettersInColumnName
    ,tmp_colNum
    ,tmp_newColNum
    ,tmp_currentLetterPower
    ,tmp_currentLetterNumber
  )

  return(tmp_colLetter)

}

