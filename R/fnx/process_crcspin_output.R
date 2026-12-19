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
