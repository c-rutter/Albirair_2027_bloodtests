# identify which test
id_test <- function(param, i) {
      substit_test <- c(paste0(c("p", "f"), "_test"))
      paste0(substr(substit_test[i], start = 1, stop = 1), "_", param)
}