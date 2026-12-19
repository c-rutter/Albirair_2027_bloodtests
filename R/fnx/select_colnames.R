# Select columns for analysis
select_colnames <- function(pattern1, pattern2, dset) {
      sort(names(dset)[str_detect(names(dset), pattern1) & str_detect(names(dset), pattern2)])
}