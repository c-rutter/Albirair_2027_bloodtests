#' @title A function for calculating scenario-specific changes with switching in a selected metric
#' @author Mohamed Albirair, MBBS, MPH, PhD
#' @param metric_inpt The selected metric, either one of: "costs", "icer_ly", "icer_qaly", "ly", "nmb_100", "nmb_120", "nmb_150"   "qaly"
#' @param cohort_input Target age cohort: 55 or 65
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