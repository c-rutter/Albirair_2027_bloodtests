#------------------------------------------------------------------------------#
# Cost-effectiveness threshold analysis of blood-based tests 
# for colorectal cancer screening code repository
#
# Author: Pedro Nascimento de Lima
# See README.md for information on usage and licensing
#------------------------------------------------------------------------------#

# This function reads a spreadsheet, cleans its names, unselects undesired rows and
# unselects columns that are duplicated

read_inputs <- function(spreadsheet_path) {
  sheets <- readxl::excel_sheets(spreadsheet_path)
  inp <- lapply(sheets, function(x) {
    readxl::read_xlsx(path = spreadsheet_path, sheet = x) %>%
      janitor::clean_names() #%>%
      # filter(include) %>%
      # select(-include)
  })

  names(inp) <- sheets

  for (i in 2:length(inp)) {
    # unselect non-id duplicated names

    prior_names <- unlist(lapply(inp[1:i - 1], colnames))

    df_names <- names(inp[[i]])

    non_id_cols <- df_names[df_names %in% prior_names]

    non_id_cols <- non_id_cols[!grepl("_id", non_id_cols)]

    inp[[i]] <- inp[[i]] %>% select(-any_of(non_id_cols))
  }

  return(inp)
}
