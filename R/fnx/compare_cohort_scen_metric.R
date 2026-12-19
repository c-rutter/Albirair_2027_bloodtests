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