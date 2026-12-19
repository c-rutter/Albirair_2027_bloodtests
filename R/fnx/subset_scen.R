#' @title Subset to and arrange target simulation scenarios
#' @author Mohamed Albirair, MBBS, MPH, PhD

subset_scen <- function(dset) {
      
      dset %>% 
            filter(# scen: "no-screening"
                  scen_lab == s$scen_lab_full[1] |
                  
                  # scen: "stay-the-course" + perfect and imperfect adh
                  (scen_lab == s$scen_lab_full[2] &
                         ((p_adh == 1.0 & f_adh == 1.0 & fucol_adh == 1.0) |
                                (p_adh == 0.5 & f_adh == 0.5))) |            # & fucol_adh == 1
                  
                  # scen: "blood-test-new-uptake" + perfect and imperfect adh
                  (scen_lab == s$scen_lab_full[3] &
                         ((p_adh == 1.0 & f_adh == 1.0 & fucol_adh == 1.0) |
                                (p_adh == 1.0 & f_adh == 0.7))) |            # & fucol_adh == 1
                  
                  # scen: "blood-test-switch + perfect and imperfect adh
                  (scen_lab == s$scen_lab_full[4] &
                         ((p_adh == 1.0 & f_adh == 1.0 & fucol_adh == 1.0) |
                                (p_adh == 0.5 & f_adh == 0.7)))              # & fucol_adh == 1
            ) %>%
            
            filter(fucol_adh != 0.8) %>% 
            
            filter(case_when(scen_lab == s$scen_lab_full[2] &                # stay-the-course
                                   p_test != "colonoscopy" &
                                   p_adh == 0.5 ~ f_adh == 0.5 & (fucol_adh %in% c(0.5, 1)),
                             .default = TRUE),
                   case_when(scen_lab == s$scen_lab_full[4] &                # blood-test-switch
                                   p_test != "colonoscopy" &
                                   p_adh == 0.5 ~ f_adh == 0.7 & (fucol_adh %in% c(0.5, 1)),
                             .default = TRUE)) %>% 
            
            # Categorize scenarios
            mutate(scen_ctg = case_when(cohort == 55 & p_adh == 1.0 & f_adh == 1.0 ~ "perf_55",
                                        cohort == 55 & f_adh < 1                   ~ "imperf_55",
                                        cohort == 65 & p_adh == 1.0 & f_adh == 1.0 ~ "perf_65",
                                        cohort == 65 & f_adh < 1                   ~ "imperf_65"))
      
}
