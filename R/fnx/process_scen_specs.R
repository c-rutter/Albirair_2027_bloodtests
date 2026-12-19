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
