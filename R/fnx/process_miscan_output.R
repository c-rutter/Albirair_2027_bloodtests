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
