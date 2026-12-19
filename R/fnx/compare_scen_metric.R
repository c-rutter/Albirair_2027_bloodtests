#' @title A function for processing simulation and calculating the average outcome / per person
#' @author Mohamed Albirair, MBBS, MPH, PhD
#' @param run_data Output from simulation model
#' @param ref_scen_lab The label of scenario defined as the reference scenario for calculating outcomes
#' @param trgt_scen_lab The label of scenario target scenario for calculating outcomes
#' @param cohort_input Target age cohort: 55 or 65
#' @param adh_input The label that defines whether scenarios have minimal or maximal adherence
#' @returns A tablulated output that shows reference scenario, target scenario,
#'          test modality, and corresponding outcome values


compare_scen_metric <- function(run_data,
                                ref_scen_lab  = s$scen_lab_full,
                                trgt_scen_lab = s$scen_lab_full,
                                cohort_inpt   = NULL,
                                adh_inpt      = c("min", "max")) {
      
      ref_scen_lab  <- match.arg(ref_scen_lab)
      trgt_scen_lab <- match.arg(trgt_scen_lab)
      
      # Define adh bounds
      fnx <- switch(adh_inpt,
                    "min" = min,
                    "max" = max)
      
      # run_data <- get(x = run_data)
      
      # Extract run lab
      # run_lab <- detect_run(x = {{run_data}})
      
      combined_scen <- run_data %>% 
            # Process scenarios
            filter(scen_lab %in% c(ref_scen_lab, trgt_scen_lab)) %>% 
            
            # Conditionally, subset to cohorts of choice, upon value entry
            filter(if (!is.null(cohort_inpt)) cohort == cohort_inpt else TRUE) %>% 
            
            group_by(scen_lab, p_test, run, cohort, fucol_adh) %>%
            
            # Special scenarios, particularly when adh is minimal
            filter(case_when(
                  
                  # 1) Switching to blood from all tests except colonoscopy among 55
                  (p_test != "colonoscopy" | (p_test == "colonoscopy" & cohort == 65)) &
                        identical(fnx, min) &
                        scen_lab  == "blood-test-switch" ~
                        p_adh     == min(p_adh) & 
                        f_adh     == p_adh + 0.2, # & 
                        # fucol_adh == min(fucol_adh),
                  
                  # 2) Switching from colonoscopy among 55
                  # Q: What should I do here? Should it be NA or should it be set to perfect adherence?
                  # i.e., in the imperfect adherence scenario among 55 YOs,
                  # colonoscopy adherence will always be perfect? I'm now (9/14/2025) thinking it should be the latter...
                  identical(fnx, min) & scen_lab %in% c("stay-the-course", "blood-test-switch") & 
                        p_test    == "colonoscopy" & cohort == 55 ~ NA,
                        # p_adh     == min(p_adh) &
                        # # f_adh     == p_adh &
                        # fucol_adh == min(fucol_adh),
                  
                  # 3) Other scenarios with either min or max adh
                  TRUE ~
                        p_adh     == fnx(p_adh) &
                        f_adh     == fnx(f_adh)# &
                        # fucol_adh == fnx(fucol_adh)
            )) %>% 
            filter(case_when(identical(fnx, max) ~ fucol_adh == 1.0,
                             TRUE                ~ TRUE)) %>% 
            ungroup() %>% 
            
            unite(col = switch_lab, c(p_test, f_test), sep = "/", remove = FALSE) %>%
            mutate(temp = fucol_adh, .after = f_test) %>% 
            unite(col = adh_lab, c(p_adh, f_adh, fucol_adh), sep = "/", remove = TRUE) %>%
            rename(fucol_adh = temp) %>% 
            mutate(across(adh_lab, ~ str_replace_all(., "1", "1.0")))
      
      # Create reference scenario set
      ref_set <- combined_scen %>%
            filter(scen_lab == ref_scen_lab) %>%
            group_by(p_test, cohort, weight, run, fucol_adh, scen_ctg) %>%
            reframe(ref_scen     = switch_lab[scen_lab == ref_scen_lab],
                    adh_scen     = adh_lab[scen_lab == ref_scen_lab],
                    adh_scen_lab = adh_inpt,
                    ref_metric   = value[scen_lab == ref_scen_lab]) %>%
            ungroup()

      # Create target-scenario set
      trgt_set <- combined_scen %>%
            filter(scen_lab == trgt_scen_lab) %>%
            group_by(p_test, cohort, weight, run, fucol_adh, scen_ctg) %>%
            reframe(trgt_scen    = switch_lab[scen_lab == trgt_scen_lab],
                    adh_scen     = adh_lab[scen_lab == trgt_scen_lab],
                    adh_scen_lab = adh_inpt,
                    trgt_metric  = value[scen_lab == trgt_scen_lab]) %>%
            ungroup()

      # Combine 2 sets and compare
      if (identical(x = unique(ref_set$p_test),
                    y = unique(trgt_set$p_test)) &
          all(trgt_set$p_test != "none")) {
            
            comparison_set <- full_join(
                  x  = trgt_set,
                  y  = ref_set %>% select(!c(adh_scen, scen_ctg)),
                  by = join_by(cohort, p_test, weight, adh_scen_lab, run, fucol_adh) 
            )
            
      } else {
            
            comparison_set <- full_join(
                  x  = trgt_set %>% select(!c(p_test, weight)),
                  y  = ref_set %>% select(!c(p_test, adh_scen, scen_ctg)),
                  by = join_by(cohort, adh_scen_lab, run, fucol_adh)
            )
      }
      
      
      comparison_set %>%
            mutate(diff_metric = trgt_metric - ref_metric) %>%
            select(run, cohort, trgt_scen, ref_scen,
                   adh_scen, adh_scen_lab, fucol_adh, scen_ctg, weight,
                   ref_metric, trgt_metric, diff_metric) %>%
            arrange(cohort, desc(trgt_scen))
      
}