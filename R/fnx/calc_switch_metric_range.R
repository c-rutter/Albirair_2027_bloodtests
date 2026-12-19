#' @title A function for calculating the range of change in a selected metric with switching
#' @author Mohamed Albirair, MBBS, MPH, PhD
#' @param metric_input A data set capturing scenario-specific changes in a selected metric
#' @param metric_lab A user-defined label of the metric
#' @param by_test A binary TRUE/FALSE input to dissagregate outputs by "prior" screening modality
#' @returns A summary table showing the range of change with switching in a selected metric


calc_switch_metric_range <- function(metric_inpt,
                                     metric_lab,
                                     by_test = FALSE) {
      
      if (by_test) {
            grouping_var <- c("test", "cohort", "run", "adh")
      } else {
            grouping_var <- c("cohort", "run", "adh")
      }
      
      metric_inpt %>% 
            group_by(across(all_of(grouping_var))) %>%
            reframe(min_change = min(diff_metric),
                    max_change = max(diff_metric)) %>%
            mutate(metric = metric_lab, .before = 1)
}