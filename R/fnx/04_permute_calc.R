################################################################################
### Interpolating Cohort-Level Outcomes across Initiation and Switching Levels #
################################################################################


#' @title A function to expand simulation scenario outcome with p_uptake and p_switch permutations
#' @author Mohamed Albirair, MBBS, MPH, PhD; Claude

get_mix_components <- function(dat,
                               icer        = FALSE,
                               by_test     = FALSE,
                               switch_mult = NULL) {
      
      ## Checks----------------------------------------------------------------#
      if (icer %!in% c(TRUE, FALSE)){
            stop("Invalid input to the logical `icer` argument.")
      }
      
      if (by_test %!in% c(TRUE, FALSE)){
            stop("Invalid input to the logical `by_test` argument.")
      }
      
      ## Define grouping variables
      full_grp_vrs <- c("metric", "cohort", "run", "test", "adh_scen_lab", "fucol_adh", "metric_lab")
      
      if (icer) {
            if (by_test) {
                  grp_vrs <- full_grp_vrs
            } else {
                  grp_vrs <- setdiff(full_grp_vrs, "test")
            }
            
      } else {
            if (by_test) {
                  grp_vrs <- setdiff(full_grp_vrs, "metric_lab")
            } else {
                  grp_vrs <- setdiff(full_grp_vrs, c("test", "metric_lab"))
            }
            
      }
      
      metric_cols <- names(dat)[str_detect(string = names(dat), pattern = "_metric$")] # (trgt|diff)
      
      ## Tests that appear as the origin of a switch; default multiplier = 1
      mult_tbl <- dat %>%
            filter(label == "Switch") %>%
            mutate(test = str_split_i(string = trgt_scen, pattern = "/", i = 1)) %>%
            distinct(test) %>%
            mutate(mult = 1)
      
      if (!is.null(switch_mult)) {
            if (!is.numeric(switch_mult) || is.null(names(switch_mult)) ||
                anyNA(switch_mult) || any(switch_mult < 0 | switch_mult > 1)) {
                  stop("switch_mult must be a named numeric vector with values in [0, 1].")
            }
            unknown <- setdiff(names(switch_mult), mult_tbl$test)
            if (length(unknown) > 0) {
                  stop("Not found among switch-from tests: ", paste(unknown, collapse = ", "),
                       ". Available: ", paste(mult_tbl$test, collapse = ", "))
            }
            mult_tbl$mult[match(names(switch_mult), mult_tbl$test)] <- switch_mult
      }
      
      ## Cobmine both data sets to allow selecting screening modality/test
      left_join(x  = dat %>% mutate(test = str_split_i(trgt_scen, "/", i = 1)),
                y  = mult_tbl,
                by = "test") %>%
            mutate(mult = replace_na(mult, 0)) %>%
            pivot_longer(cols      = all_of(metric_cols),
                         names_to  = "out_metric",
                         values_to = "value") %>% 
            mutate(out_metric = factor(x      = out_metric,
                                       levels = c("ref_metric", "trgt_metric", "diff_metric",
                                                  "wt_ref_metric", "wt_trgt_metric", "wt_diff_metric"))) %>% 
            
            # Run calculations by (previously-defined) grouping variables along with outcome metric
            group_by(across(all_of(grp_vrs)), out_metric) %>%
            summarise(uptake_sum = sum(value[label == "Initiate"]),
                      # statq_sum  = sum(value[label == "Status-quo"]),
                      switch_sum = sum(value[label == "Switch"] * mult[label == "Switch"]), # -
                                    # sum(value[label == "Status-quo"] * mult[label == "Status-quo"]),
                      .groups  = "drop") # %>% view()
}

apply_mix <- function(components, interval = 0.25) {
      grid <- expand_grid(p_uptake = round(seq(0, 1, interval), 10),
                          p_switch = round(seq(0, 1, interval), 10))
      components %>%
            cross_join(grid) %>%
            mutate(pop_metric = uptake_sum * p_uptake + switch_sum * p_switch) %>% # statq_sum + 
            select(-c(uptake_sum, switch_sum)) # statq_sum, 
}

permute_uptake_switch <- function(dat,
                                  icer        = FALSE,
                                  by_test     = FALSE,
                                  interval    = 0.25,
                                  switch_mult = NULL) {
      
      # Define grouping variables
      full_grp_vrs <- c("metric", "cohort", "run", "test", "adh_scen_lab", "metric_lab")
      
      dat %>%
            get_mix_components(icer = icer,
                               by_test = by_test,
                               switch_mult = switch_mult) %>%
            apply_mix(interval) %>%
            # pivot_wider(# id_cols     = !c(out_metric, pop_metric),
            #             names_from  = out_metric,
            #             values_from = pop_metric) %>%
            arrange(across(any_of(c(full_grp_vrs, "p_uptake", "p_switch"))))
}