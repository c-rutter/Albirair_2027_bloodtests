################################################################################
### Functions for Processing Model Runs ########################################
################################################################################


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

################################################################################

# Rename runs output according to AGA template
process_crcspin_output <- function(run_output) {
      run_output %>% 
            #-----------------------------------Names now match inp$cea_weights#
            mutate(
                  # FIT
                  n_have_fit = rowSums(across(all_of(select_colnames("have", "FIT", run_output)), ~ .), na.rm = TRUE),
                  n_skip_fit = rowSums(across(all_of(select_colnames("skip", "FIT", run_output)), ~ .), na.rm = TRUE),
                  n_pos_fit  = rowSums(across(all_of(select_colnames("pos", "FIT", run_output)), ~ .), na.rm = TRUE),
                  n_neg_fit  = n_have_fit - n_pos_fit,
                  
                  # mt-sDNA
                  n_have_mts_dna = rowSums(across(all_of(select_colnames("have", "mtsDNA", run_output)), ~ .), na.rm = TRUE),
                  n_skip_mts_dna = rowSums(across(all_of(select_colnames("skip", "mtsDNA", run_output)), ~ .), na.rm = TRUE),
                  n_pos_mts_dna  = rowSums(across(all_of(select_colnames("pos", "mtsDNA", run_output)), ~ .), na.rm = TRUE),
                  n_neg_mts_dna  = n_have_mts_dna - n_pos_mts_dna,
                  
                  # Blood
                  #-------------------why is there a test 1 blood (p_test == blood)?!#
                  n_have_blood = rowSums(across(all_of(select_colnames("have", "blood", run_output)), ~ .), na.rm = TRUE),
                  n_skip_blood = rowSums(across(all_of(select_colnames("skip", "blood", run_output)), ~ .), na.rm = TRUE),
                  n_pos_blood = rowSums(across(all_of(select_colnames("pos", "blood", run_output)), ~ .), na.rm = TRUE),
                  n_neg_blood = rowSums(across(all_of(select_colnames("neg", "blood", run_output)), ~ .), na.rm = TRUE),
                  # n_have_blood = rowSums(across(select_colnames("have", "blood", run_output))),
                  # n_skip_blood = rowSums(across(select_colnames("skip", "blood", run_output))),
                  # n_pos_blood  = rowSums(across(select_colnames("pos", "blood", run_output))),
                  n_neg_blood  = n_have_blood - n_pos_blood,
                  
                  # Colonoscopy
                  n_have_scrcol = rowSums(across(all_of(select_colnames("have", "col", run_output)), ~ .), na.rm = TRUE),
                  n_skip_scrcol = rowSums(across(all_of(select_colnames("skip", "col", run_output)), ~ .), na.rm = TRUE),
                  n_pos_scrcol  = rowSums(across(all_of(select_colnames("pos", "col", run_output)), ~ .), na.rm = TRUE),
                  n_neg_scrcol  = n_have_scrcol - n_pos_scrcol
            ) %>% 
            
            rename(
                  # To match AGA output template
                  block_id           = block.id,
                  screening_exp_id   = screening.exp.id,
                  
                  #--------------------don't work for the no-screening scenario#
                  n_pos_fucol        = n_pos_followup,
                  n_neg_fucol        = n_neg_followup,
                  n_pos_survcol      = n_pos_surveil,
                  n_neg_survcol      = n_neg_surveil,
                  #------------------------------------------------------------#
                  
                  n_CRCstageI_scr    = n_crc_screen_I,
                  n_CRCstageII_scr   = n_crc_screen_II,
                  n_CRCstageIII_scr  = n_crc_screen_III,
                  n_CRCstageIV_scr   = n_crc_screen_IV,
                  n_CRCstageI_surv   = n_crc_surveil_I,
                  n_CRCstageII_surv  = n_crc_surveil_II,
                  n_CRCstageIII_surv = n_crc_surveil_III,
                  n_CRCstageIV_surv  = n_crc_surveil_IV,
                  n_CRCstageI_sym    = n_crc_clinic_I,
                  n_CRCstageII_sym   = n_crc_clinic_II,
                  n_CRCstageIII_sym  = n_crc_clinic_III,
                  n_CRCstageIV_sym   = n_crc_clinic_IV,
                  n_CRC_dth          = n_crc_deaths,
                  n_compl_dth        = n_complications_deaths,
                  n_oc_dth           = n_othercause_deaths,
                  ly                 = ly_pop,
                  ly_nocrc           = ly_crcfree_pop,
                  # explain these states?
                  ly_crcI_initial    = ly_crc_initial_I,
                  ly_crcII_initial   = ly_crc_initial_II,
                  ly_crcIII_initial  = ly_crc_initial_III,
                  ly_crcIV_initial   = ly_crc_initial_IV,
                  ly_crcI_contin     = ly_crc_continu_I,
                  ly_crcII_contin    = ly_crc_continu_II,
                  ly_crcIII_contin   = ly_crc_continu_III,
                  ly_crcIV_contin    = ly_crc_continu_IV,
                  ly_crcI_termcrc    = ly_crc_termcrc_I,
                  ly_crcII_termcrc   = ly_crc_termcrc_II,
                  ly_crcIII_termcrc  = ly_crc_termcrc_III,
                  ly_crcIV_termcrc   = ly_crc_termcrc_IV,
                  ly_crcI_termoc     = ly_crc_termoc_I,
                  ly_crcII_termoc    = ly_crc_termoc_II,
                  ly_crcIII_termoc   = ly_crc_termoc_III,
                  ly_crcIV_termoc    = ly_crc_termoc_IV
            ) %>% 
            # Update: 2/4/2025 new variables from CRC-SPIN runs
            # mutate(n_oc_dth = n_deaths_oc_wo_crc + n_deaths_oc_w_crc) %>%
            
            replace(is.na(.), 0)
}

################################################################################

# Rename runs output according to AGA template
process_miscan_output <- function(run_output) {
      run_output %>% 
            rename(
                  # To match AGA output template
                  n_pos_mts_dna      = n_pos_mtsdna,
                  n_neg_mts_dna      = n_neg_mtsdna,
                  n_pos_blood        = n_pos_bloodbased,
                  n_neg_blood        = n_neg_bloodbased,
                  
                  n_CRCstageI_scr    = n_crcstagei_scr,
                  n_CRCstageII_scr   = n_crcstageii_scr,
                  n_CRCstageIII_scr  = n_crcstageiii_scr,
                  n_CRCstageIV_scr   = n_crcstageiv_scr,
                  n_CRCstageI_sym    = n_crcstagei_sym,
                  n_CRCstageII_sym   = n_crcstageii_sym,
                  n_CRCstageIII_sym  = n_crcstageiii_sym,
                  n_CRCstageIV_sym   = n_crcstageiv_sym,
                  n_CRC_dth          = n_crc_dth,
                  n_compl_dth        = n_compl_dth,
                  ly_crcI_initial    = ly_crci_initial,
                  ly_crcII_initial   = ly_crcii_initial,
                  ly_crcIII_initial  = ly_crciii_initial,
                  ly_crcIV_initial   = ly_crciv_initial,
                  ly_crcI_contin     = ly_crci_contin,
                  ly_crcII_contin    = ly_crcii_contin,
                  ly_crcIII_contin   = ly_crciii_contin,
                  ly_crcIV_contin    = ly_crciv_contin,
                  ly_crcI_termcrc    = ly_crci_termcrc,
                  ly_crcII_termcrc   = ly_crcii_termcrc,
                  ly_crcIII_termcrc  = ly_crciii_termcrc,
                  ly_crcIV_termcrc   = ly_crciv_termcrc,
                  ly_crcI_termoc     = ly_crci_termoc,
                  ly_crcII_termoc    = ly_crcii_termoc,
                  ly_crcIII_termoc   = ly_crciii_termoc,
                  ly_crcIV_termoc    = ly_crciv_termoc
            ) %>% 
            
            mutate(n_skip_fit = p_adh * (n_pos_fit + n_neg_fit)) %>% 
            
            replace(is.na(.), 0)
}

################################################################################

# Select columns for analysis
select_colnames <- function(pattern1, pattern2, dset) {
      sort(names(dset)[str_detect(names(dset), pattern1) & str_detect(names(dset), pattern2)])
}

################################################################################

# Scenario specifications
process_scen_spec <- function(path) {
      inp <- read_inputs(path) # "data/substit_scenarios.xlsx")
      inp$scenarios$include <- as.logical(inp$scenarios$include)
      
      #----------------------Update 2026/03/28, based on discussion with John Inadomi#
      # https://www.ainvest.com/news/medicare-1-495-reimbursement-guardant-health-shield-test-10m-revenue-boost-2503/
      # https://trial.medpath.com/news/a841d415750df568/cms-grants-adlt-status-to-guardant-health-s-shield-blood-test-for-colorectal-cancer-screening#google_vignette
      inp$cea_weights$costs <- ifelse(test = inp$cea_weights$pop == "age >= 65" & 
                                            inp$cea_weights$type == "events" &
                                            inp$cea_weights$subtype == "tests" &
                                            grepl(pattern = "blood",
                                                  x = inp$cea_weights$variable),
                                      yes  = 1495,
                                      no   = inp$cea_weights$costs)
      #------------------------------------------------------------------------------#
      inp$scenarios$scen_lab <- ifelse(test = inp$scenarios$scen_lab == "discontinue-FIT",
                                       yes  = "discontinue-screening",
                                       no   = inp$scenarios$scen_lab)
      
      inp$sensitivity$include <- TRUE
      
      return(inp)
}

################################################################################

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
