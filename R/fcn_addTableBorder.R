
# -------------------------------------------------------------------------
# ClusterStories Function
# Function to add a border to a given set of cells
# BHC
# Updated: 2025-10-10
# -------------------------------------------------------------------------

# Function to add a border to a given set of cells
addTableBorder <- function(tmp_table_workbook, tmp_table_sheet, tmp_table_startRow, tmp_table_endRow, tmp_table_startCol, tmp_table_endCol, runQuietly = TRUE)
{

  # addTableBorder(,
  #   , tmp_table_startRow =
  #   , tmp_table_endRow   =
  #   , tmp_table_startCol =
  #   , tmp_table_endCol   =
  # )


  # tmp_table_workbook <- tmp_wb # DELETE
  # tmp_table_sheet <- "Cluster Sizes" # DELETE
  # tmp_table_startRow <- 5 # DELETE
  # tmp_table_endRow <- 10 # DELETE
  # tmp_table_startCol <- 7 # DELETE
  # tmp_table_endCol <- 12 # DELETE


  # Example syle application
  # addStyle(tmp_wb, "Cluster Sizes", style=tmp_style_pctZeroOne, rows = tmp_rowI_rowPropTable, cols = tmp_colJ_rowPropTable)

  # Create styles for table borders
  tmp_style_tableBorder_top <- createStyle(border = 'top')
  tmp_style_tableBorder_right <- createStyle(border = 'right')
  tmp_style_tableBorder_bottom <- createStyle(border = 'bottom')
  tmp_style_tableBorder_left <- createStyle(border = 'left')


  # Check inputs for start < end for rows
  if(tmp_table_startRow > tmp_table_endRow)
  {
    print(paste0("ERROR: [tmp_table_startRow] must be less than or equal to [tmp_table_endRow] (", tmp_table_startRow, " > ", tmp_table_endRow, ")"))
    return()
  }

  # Check inputs for start < end for cols
  if(tmp_table_startCol > tmp_table_endCol)
  {
    print(paste0("ERROR: [tmp_table_startCol] must be less than or equal to [tmp_table_endCol] (", tmp_table_startCol, " > ", tmp_table_endCol, ")"))
    return()
  }


  # Set top border of table
  addStyle(tmp_table_workbook, tmp_table_sheet, style=tmp_style_tableBorder_top, rows = tmp_table_startRow, cols = c(tmp_table_startCol:tmp_table_endCol), gridExpand = TRUE, stack = TRUE)
  # Set right border of table
  addStyle(tmp_table_workbook, tmp_table_sheet, style=tmp_style_tableBorder_right, rows = c(tmp_table_startRow:tmp_table_endRow), cols = tmp_table_endCol, gridExpand = TRUE, stack = TRUE)
  # Set bottom border of table
  addStyle(tmp_table_workbook, tmp_table_sheet, style=tmp_style_tableBorder_bottom, rows = tmp_table_endRow, cols = c(tmp_table_startCol:tmp_table_endCol), gridExpand = TRUE, stack = TRUE)
  # Set left border of table
  addStyle(tmp_table_workbook, tmp_table_sheet, style=tmp_style_tableBorder_left, rows = c(tmp_table_startRow:tmp_table_endRow), cols = tmp_table_startCol, gridExpand = TRUE, stack = TRUE)


  if(!runQuietly)
  {
    print(
      paste0(
        "Border applied to '"
        , tmp_table_sheet
        ,"' sheet for cells "
        , convertNumberToColumnLetter(tmp_table_startCol)
        , tmp_table_startRow
        ," to "
        , convertNumberToColumnLetter(tmp_table_endCol)
        , tmp_table_endRow
      )
    )
  }

}
