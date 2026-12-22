################################################################################
### A groups of custom functions for metric calculations and comparisons across groups
################################################################################


#' @title A function for calculating scenario-specific changes with switching in a selected metric
#' @author Mohamed Albirair, MBBS, MPH, PhD
#' @param metric_inpt The selected metric, either one of: "costs", "icer_ly", "icer_qaly", "ly", "nmb_100", "nmb_120", "nmb_150"   "qaly"
#' @param cohort_input Target age cohort: 55 or 65
#' @param refine for producing publication-quality output
#' @returns A tablulated output that shows scenario-specific parameters and corresponding changes with switching in a selected outcome metric


calc_switch_metric <- function(metric_inpt = c("costs", "icer_ly", "icer_qaly", "ly",
                                               "nmb_100", "nmb_120", "nmb_150", "qaly"),
                               allscen_lab = s$scen_lab_full,
                               refine      = FALSE) {
      
      metric_inpt <- match.arg(metric_inpt)
      
      ## Checks
      if (length(refine) != 1 | refine %!in% c(TRUE, FALSE)) {
            stop("Wrong input to the `refine` argument: only logical input!")
      }
      
      if (metric_inpt %!in% intersect(x = names(cea_out_list$crcspin),
                                      y = names(cea_out_list$miscan))) {
            stop("Inputted value to metric_inpt not identified. Please make sure it is one of the following: costs, icer_ly, icer_qaly, ly, nmb_100, nmb_120, nmb_150, qaly")
      }
      
      out <- full_join(
            # Switching metric in CRC-SPIN
            x  = full_join(
                  x  = compare_scen_metric(run_data      = cea_out_list$crcspin[[metric_inpt]],
                                           ref_scen_lab  = allscen_lab[2], # "stay-the-course",
                                           trgt_scen_lab = allscen_lab[4], # "blood-test-switch",
                                           adh_inpt      = "max"),
                  y  = compare_scen_metric(run_data      = cea_out_list$crcspin[[metric_inpt]],
                                           ref_scen_lab  = allscen_lab[2], # "stay-the-course",
                                           trgt_scen_lab = allscen_lab[4], # "blood-test-switch",
                                           adh_inpt      = "min"),
                  by = join_by(run, cohort, trgt_scen, ref_scen, adh_scen, adh_scen_lab, fucol_adh,
                               scen_ctg, weight, ref_metric, trgt_metric, diff_metric)
            ), # %>% mutate(run = "CRC-SPIN"),
            
            # Switching metric in MISCAN
            y  = full_join(
                  x  = compare_scen_metric(run_data      = cea_out_list$miscan[[metric_inpt]],
                                           ref_scen_lab  = allscen_lab[2], # "stay-the-course",
                                           trgt_scen_lab = allscen_lab[4], # "blood-test-switch",
                                           adh_inpt      = "max"),
                  y  = compare_scen_metric(run_data      = cea_out_list$miscan[[metric_inpt]],
                                           ref_scen_lab  = allscen_lab[2], # "stay-the-course",
                                           trgt_scen_lab = allscen_lab[4], # "blood-test-switch",
                                           adh_inpt      = "min"),
                  by = join_by(run, cohort, trgt_scen, ref_scen, adh_scen, adh_scen_lab, fucol_adh,
                               scen_ctg, weight, ref_metric, trgt_metric, diff_metric)
            ), # %>% mutate(run = "MISCAN"),
            
            by = join_by(run, cohort, trgt_scen, ref_scen, adh_scen, adh_scen_lab, scen_ctg,
                         fucol_adh, weight, ref_metric, trgt_metric, diff_metric)
      ) %>% 
            
            # https://stackoverflow.com/questions/33683862/first-entry-from-string-split
            mutate(test = str_split_i(string = trgt_scen, pattern = "/", i = 1)) %>% 
            # filter(!(adh_scen_lab == "min" & test == "colonoscopy")) %>% 
            mutate(test   = factor(x      = test,
                                   levels = c("FIT", "mtsDNA", "colonoscopy"),
                                   labels = c("FIT", "mt-sDNA", "Colonoscopy")),
                   adh    = factor(x      = adh_scen_lab,
                                   levels = c("max", "min"),
                                   labels = c("Perfect", "Imperfect")),
                   metric = metric_inpt)
      
      if (refine) {
            out <- select(Metric              = metric,
                          Cohort              = cohort,
                          Adherence           = adh,
                          Model               = run,
                          Modality            = test,
                          `F/U col adherence` = scales::label_percent(accuracy = 1)(fucol_adh),
                          Weight              = weight,
                          `Value (baseline)`  = ref_metric,
                          `Value (switching)` = trgt_metric,
                          `Increment`         = diff_metric)
      }
      
      return(out)
}

################################################################################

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

################################################################################

#' @title A function for processing simulation and calculating the average outcome / per person
#' @author Mohamed Albirair, MBBS, MPH, PhD
#' @param run_data Output from simulation model
#' @param ref_scen_lab The label of scenario defined as the reference scenario for calculating outcomes
#' @param trgt_scen_lab The label of scenario target scenario for calculating outcomes
#' @param cohort_input Target age cohort: 55 or 65
#' @param adh_input The label that defines whether scenarios have minimal or maximal adherence
#' @returns A tabulated output that shows reference scenario, target scenario,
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

################################################################################

#' @title A function for calculating cohort-level, projected weighted outcomes per person
#' @author Mohamed Albirair, MBBS, MPH, PhD
#' @param metric_inpt Target outcome metric to be projected
#' @param cohort_input Target age cohort: 55 or 65
#' @param adh_input A binary variable indicating "max" (perfect) or "min" (imperfect) adherence
#' @param refine A binary variable indicating whether or not the function output
#'               is refined to be publication ready
#' @param switch A binary variable indicating whether or not the function
#'               operates only on "switching" (from other modalities) scenarios 
#' @returns A tablulated output that shows reference scenario, target scenario,
#'          test modality, and corresponding outcome values


compare_cohort_scen_metric <- function(metric_inpt = c("costs", "ly", "qaly",
                                                       "nmb_120", "nmb_100", "nmb_150",
                                                       "colonoscopies", "n_crc_cases",
                                                       "n_crc_dth", "n_compl"),
                                       # cohort_input = NULL, #-------------TBD!
                                       adh_inpt    = NULL,
                                       refine      = FALSE,
                                       switch      = FALSE) {
      
      ## Validation
      metric_inpt   <- match.arg(metric_inpt)
      
      ## Checks
      if (length(refine) != 1 | refine %!in% c(TRUE, FALSE)) {
            stop("Wrong input to the `refine` argument: only logical input!")
      }
      
      if (length(switch) != 1 | switch %!in% c(TRUE, FALSE)) {
            stop("Wrong input to the `switch` argument: only logical input!")
      }
      
      # if (length(cohort_input) == 1) {
      #       rep_val <- 1
      #       
      # } else if (is.null(cohort_input)) {
      #       cohort_input <- c(55, 65)
      #       rep_val      <- 2
      #       
      # } else if (cohort_input %!in% c(55, 65)) {
      #       stop("Incorrect cohort value inputted. It can either be 55 or 65.")
      # }
      
      if (length(adh_inpt) == 1) {
            rep_val <- 1
            
      } else if (is.null(adh_inpt)) {
            adh_inpt <- c("min", "max")
            rep_val  <- 2
            
      } else if (adh_inpt %!in% c("min", "max")) {
            stop("Incorrect adherence bound inputted. It can either be 'min' or 'max'.")
      }
      
      ## Grid of all input params
      param_grid <- expand_grid(
            run_data = list(crcspin = cea_out_list$crcspin[[metric_inpt]],
                            miscan  = cea_out_list$miscan[[metric_inpt]]),
            adh_ctg  = adh_inpt
      ) %>% 
            mutate(model = names(run_data), .before = 1)
      
      ## Outcomes among new blood test uptakers
      blood_uptakers <- pmap(
            .l = param_grid,
            .f = function(run_data, adh_ctg, ...) { # added "..." to ignore any extra columns
                  compare_scen_metric(run_data      = run_data,
                                      ref_scen_lab  = s$scen_lab_full[1], # "no-screening",
                                      trgt_scen_lab = s$scen_lab_full[3], # "blood-test-new-uptake",
                                      adh_inpt      = adh_ctg)
            }
      ) %>% 
            list_rbind()
      
      ## Outcomes among switchers to blood tests
      switchers_vs_ref <- pmap(
            .l = param_grid,
            .f = function(run_data, adh_ctg, ...) {
                  compare_scen_metric(run_data      = run_data,
                                      ref_scen_lab  = s$scen_lab_full[2], # "stay-the-course"
                                      trgt_scen_lab = s$scen_lab_full[4], # "blood-test-switch"
                                      adh_inpt      = adh_ctg)
            }
      ) %>% 
            list_rbind()
      
      
      
      if (switch) {
            
            out <- switchers_vs_ref
            
            if (refine) {
                  out <- out %>% 
                        # Refinements for publication
                        mutate(ref_scen  = str_extract(string  = ref_scen,
                                                       pattern = "^[^/]+"),        # Anything before the 1st "/"
                               trgt_scen = str_extract(string  = trgt_scen,
                                                       pattern = "(?<=/).*")) %>%  # anything after the 1st "/"
                        arrange(cohort, adh_scen_lab, metric, run) %>% 
                        select(Metric               = metric,
                               Cohort              = cohort,
                               Adherence           = adh,
                               Model               = run,
                               `Prior modality`     = ref_scen,                       # Anything before the 1st "/"
                               `Future modality`    = trgt_scen,                      # anything after the 1st "/"
                               Weight               = weight,
                               `Value (baseline)`  = ref_metric,
                               `Value (switching)` = trgt_metric,
                               `Increment`         = diff_metric)
            }
            
      } else {
            out <- bind_rows(
                  blood_uptakers %>%
                        mutate(wt_ref_metric  = ref_metric * weight,
                               wt_trgt_metric = trgt_metric * weight,
                               label          = "Initiate"),
                  switchers_vs_ref %>%
                        mutate(wt_ref_metric  = ref_metric * weight,
                               wt_trgt_metric = trgt_metric * weight,
                               label          = "Switch")
            ) %>% 
                  mutate(diff_metric    = trgt_metric - ref_metric,
                         wt_diff_metric = wt_trgt_metric - wt_ref_metric) %>% 
                  mutate(metric = metric_inpt, .before = 1) %>% 
                  arrange(cohort, adh_scen_lab, run)
            
            ## Output refinement
            if (refine) {
                  blood_switch_stay <- blood_switch_stay %>% 
                        # Refinements for publication
                        mutate(ref_scen  = str_extract(string  = ref_scen,
                                                       pattern = "^[^/]+"),        # Anything before the 1st "/"
                               trgt_scen = str_extract(string  = trgt_scen,
                                                       pattern = "(?<=/).*")) %>%  # anything after the 1st "/"
                        arrange(cohort, adh_scen_lab, metric, run) %>% 
                        select(Cohort            = cohort,
                               Adherence         = adh_scen_lab,
                               Metric            = metric,
                               Model             = run,
                               `Prior modality`  = ref_scen,                       # Anything before the 1st "/"
                               `Future modality` = trgt_scen,                      # anything after the 1st "/"
                               `Scen label`      = label,
                               Baseline          = ref_metric,
                               Adoption          = trgt_metric,
                               Increment         = diff_metric,
                               Weight            = weight,
                               `Baseline (wt.)`  = wt_ref_metric,
                               `Adoption (wt.)`  = wt_trgt_metric,
                               `Increment (wt.)` = wt_diff_metric)
                  
            }
      }
      
      return(out)
}

