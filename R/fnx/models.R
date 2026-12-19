#------------------------------------------------------------------------------#
# Cost-effectiveness threshold analysis of blood-based tests 
# for colorectal cancer screening code repository
#
# Author: Pedro Nascimento de Lima
# See README.md for information on usage and licensing
#------------------------------------------------------------------------------#

# LM: 08/29/2024 I modified the function run_crcspin_nh_experiment to take as a parameter the number of people to simulate.
# Run CRCSPIN natural history model from json input.
run_crcspin_nh_experiment <- function(json_row, n_people, verbose = T){
      # Get inputs
      json_inputs <- jsonlite::unserializeJSON(json_row)
      
      # Now I'll have to use this work around.
      # I am not sure this will be sufficient.
      inputs_list <- jsonlite::unserializeJSON(json_inputs$inputs)
      
      # Instantiate model
      # To support two models, add switch statement to instantiate other models.
      model <- crcscreen$new(name = inputs_list$model_name)
      
      model$set_input(json = json_inputs$inputs)
      
      #LM Added this line:
      model$set_input("n", n_people)
      
      
      crcspin_path <- system.file(package = "crcspin")
      
      # Use the same survival files regardless of model version:
      model$set_input("crc_surv_parms_file",  paste0(crcspin_path, "/crc.surv.parms.allrace.csv"), "nh")$
            set_input("male_allmort_file",    paste0(crcspin_path, "/all.cause.mortality_all_male_2019.csv"), "nh")$
            set_input("female_allmort_file",  paste0(crcspin_path, "/all.cause.mortality_all_fem_2019.csv"), "nh")$
            set_input("size_stage_dist_file", paste0(crcspin_path, "/sizegivenstage.csv"), "nh")
      
      # Run!
      if (verbose){
            print("Experiment: ")
            print(as.vector(t(json_inputs$experiment_row)))
            print("All Inputs: ")
            print(model$inputs)
      }
      
      model$simulate_natural_history()
      
      return(model)
}


# Run CRCSPIN natural history model from json input.
run_crcspin_screening_experiment <- function(inputs_row,
                                             nh_runs_path,
                                             model_output_path,
                                             person_lesion_output_path,
                                             n_blocks,
                                             verbose = T) {
      # If inputs are json, one can read them like so:
      # json_inputs = jsonlite::unserializeJSON(json_row)
      # browser()
      # Read model from canonical path - the nh_design.id must start at 1 and be contiguous
      # model_path         <- paste0(nh_runs_path, "/instance_", inputs_row$nh_design.id, model_output_path)
      # person_lesion_path <- paste0(nh_runs_path, "/instance_", inputs_row$nh_design.id, person_lesion_output_path, inputs_row$block.id,  ".rds")
      
      model_path         <- paste0(model_output_path)
      person_lesion_path <- paste0(person_lesion_output_path, inputs_row$block.id,  ".rds")

      print(model_path)
      
      model <- readRDS(model_path)
      
      # Adjust input file locations to use the current machine location:
      crcspin_path <- system.file(package = "crcspin")
      
      model$set_input("crc_surv_parms_file", paste0(crcspin_path, "/crc.surv.parms.allrace.csv"), "nh")$
            set_input("male_allmort_file", paste0(crcspin_path, "/all.cause.mortality_all_male_2019.csv"), "nh")$
            set_input("female_allmort_file", paste0(crcspin_path, "/all.cause.mortality_all_fem_2019.csv"), "nh")$
            set_input("size_stage_dist_file", paste0(crcspin_path, "/sizegivenstage.csv"), "nh")$
            # Per Carolyn's last analysis on stage progression assumptions.
            set_input("stage_prog", list(c(Stage_I = 0.15, Stage_II = 0.15, Stage_III = 0.30, Stage_IV = 0.40)), "nh")$
            set_input(set_defaults = "fill")
      
      # Filter lesions and people in this block:
      # Assign person and lesion to model.
      person_lesion <- readRDS(person_lesion_path)
      model$lesion  <- person_lesion$lesion
      model$person  <- person_lesion$person
      person_lesion <- NULL
      
      # option to use when the full model is provided
      # model$lesion = model$lesion[p_id %in% get_people_in_block(person_ids = model$person$p_id,blocks = n_blocks, block_id = inputs_row$block.id),]
      # model$person = model$person[p_id %in% get_people_in_block(person_ids = model$person$p_id,blocks = n_blocks, block_id = inputs_row$block.id),]
      
      
      # Analysis-specific settings ----------------------------------------------
      
      # crcscreen uses NULL inputs instead of NA's so I have to do the same here.
      # if crcscreen starts using NAs, then we just need to remove this line:
      # Any input that is NA will become NULL and will therefore be removed:
      for (c in names(inputs_row)){
            if (is.na(inputs_row[, c])){
                  inputs_row[, c] <- NULL
            }
      }
      
      # Analysis-specific settings ----------------------------------------------
      
      # Colonoscopy Sensitivities
      # Defining the definitive colonoscopy sensitivities
      col_defs <- list()
      col_defs$sensitivities <- get_col_sensitivities(inputs_row$col_sens_id)
      col_defs$interpolation <- 0.5
      col_defs$crc_sensitivity <- 0.91
      col_defs$use_seen <- FALSE
      col_defs$fp_rate <- 0
      col_defs$comp_rate <- 0.0000191
      col_defs$reach <- c(rep(0.01, 5), 0.95)
      
      ###----------------------------------------------------------------------#
      
      substit_test <- c(paste0(c("p", "f"), "_test"))
      
      ###----------------------------------------------------------------------#
      for (i in seq_along(substit_test)) {
            # Screening colonoscopy
            if (inputs_row[, substit_test[i]] == "colonoscopy") {
                  model$add_test_specification(
                        name                       = "col",
                        type                       = "colonoscopy",
                        start_age                  = inputs_row[, id_test("start_age", i)],
                        interval                   = inputs_row[, id_test("intrvl", i)],
                        end_age                    = inputs_row[, id_test("stop_age", i)] + 7 / 365,
                        # followup_delay             = 30 / 365, # delay follow-up by 1 month
                        false_positive_rate        = col_defs$fp_rate,
                        death_complications_rate   = col_defs$comp_rate,
                        use_already_seen           = col_defs$use_seen,
                        reach_distribution         = col_defs$reach,
                        sensitivity_cancer_adenoma = col_defs$crc_sensitivity,
                        cutpoints_adenoma          = col_defs$sensitivities$knots,
                        sensitivity_adenoma        = col_defs$sensitivities$Sensitivity,
                        interpolation_step         = col_defs$interpolation
                  )
            } 
            
            # Add person-level test:
            if (as.logical(inputs_row$screening) & inputs_row[, substit_test[i]] %in% c("FIT", "mtsDNA", "blood")){
                  # Use the same specification for either FIT or blood test:
                  
                  # browser()
                  model$add_test_specification(
                        name                       = inputs_row[, id_test("test", i)],
                        type                       = "person",
                        start_age                  = inputs_row[, id_test("start_age", i)],
                        interval                   = inputs_row[, id_test("intrvl", i)],
                        end_age                    = inputs_row[, id_test("stop_age", i)] + 7 / 365,
                        screen_adherence_rate      = inputs_df[, id_test("adh", i)], # corresponding value from inputs_row
                        followup_adherence_rate    = inputs_df[, "fucol_adh"],
                        # followup_delay             = 30 / 365, # delay follow-up by 1 month
                        false_positive_rate        = 1 - inputs_row[, id_test("specificity", i)],
                        sensitivity_cancer_adenoma = inputs_row[, id_test("crc", i)],
                        # Note: we may also produce smooth interpolations for FIT.
                        cutpoints_adenoma          = c(0, 6, 10),
                        sensitivity_adenoma        = c(inputs_row[, id_test("s_1_5mm", i)],
                                                       inputs_row[, id_test("s_6_9mm", i)],
                                                       inputs_row[, id_test("s_10_mm", i)]),
                        # if interpolation_step NULL, it will use a step function, if interpolation_step is specified, it will interpolate
                        interpolation_step         = NULL
                  )
                  
                  # Set sensitivity method explicitly may be useful.
                  # model$set_person_test_sensitivity_method("largest")
            }
            
            
      }
      
      # Setting scheduler parms directly
      model$add_test_specification(
            name = "col", type = "colonoscopy",
            end_age = 85,
            interval = list(
                  high_risk = c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE),
                  n =         c(  11,    3,    1,    0,    11,     3,     1,     1,     0),
                  size =      c(   1,    1,   10,    0,     1,     1,    10,     1,     0),
                  interval =  c(   1,    3,    3,    5,     1,     3,     3,     7,    10)
            ),
            return_to_screen_interval = 10, tests_to_leave_surveil = 2,
            # surveil_delay = 0, surveil_adherence_rate = 1, 
            false_positive_rate        = col_defs$fp_rate,
            death_complications_rate   = col_defs$comp_rate,
            use_already_seen           = col_defs$use_seen,
            reach_distribution         = col_defs$reach,
            sensitivity_cancer_adenoma = col_defs$crc_sensitivity,
            cutpoints_adenoma          = col_defs$sensitivities$knots,
            sensitivity_adenoma        = col_defs$sensitivities$Sensitivity,
            interpolation_step         = col_defs$interpolation
      )
      
      model$set_input(name = "scheduler_options", value = list(list(strict_eligibility = TRUE)))
      
      # turn off surveillance if needed:
      # if(!as.logical(inputs_row$surveil)){
      #   model$inputs$scheduler_parms$surveillance_end_age <- 20
      # }
      
      # print model inputs
      if (verbose){
            print("Experiment Inputs Row: ")
            print(inputs_row)
            
            print("All Inputs: ")
            print(model$inputs)
      }
      
      # Summarise by male and female if needed
      # model$set_input(name = "summarise_by", value = list(c("fem", "age")))
      
      # browser()
      # Run model!
      model$simulate_screening()
      
      # Assign experiment id to summary tables:
      model$summary_table$screening.exp.id <- inputs_row$screening.exp.id
      model$summary_table$block.id <- inputs_row$block.id
      
      return(model)
}
