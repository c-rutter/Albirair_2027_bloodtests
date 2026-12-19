#' Process CEA outcomes--(modified, MA, Jan, 2025)
#'
#' This function processes cost-effectiveness analysis (CEA) outcomes.
#'
#' @param raw_results A data.frame containing raw CEA results. Must contain a scenario_id column and year column. We assume this is a dataframe with a row for each scenario id and age.
#' @param cea_weights A data.frame of weights mapping model outputs (columns in the raw_results) to final model outcomes (i.e., QALYs, Costs).
#' @param discount_rates A data.frame of discount rates for discounting outcomes.
#' @param year_discounting_starts The year from which discounting starts.
#'
#' @return A summarized data.frame of CEA outcomes with one row per scenario id.
#'
#' @details This function takes raw CEA results and performs various computations
#' to obtain summarized CEA outcomes. It adjusts for colonoscopy specificity,
#' adds complications, inflates the number of colonoscopies, maps results to outcomes,
#' arranges the data, and discounts outcomes. Finally, it summarizes the outcomes
#' across scenarios and returns the result.
#'
#' @seealso \code{\link{adjust_for_col_specificity}}, \code{\link{add_col_complications}},
#' \code{\link{inflate_number_of_colonoscopies}}, \code{\link{map_results_to_outcomes}},
#' \code{\link{discount_outcomes}}
process_cea_outcomes <- function(raw_results,
                                 cea_weights,
                                 discount_rates,
                                 year_discounting_starts = 2025) {

  raw_res <- raw_results %>%
  select(
    scen_id, year, age,
    n_pos_fit, n_skip_fit, n_neg_fit, 
    n_pos_blood, n_neg_blood, 
    n_pos_mts_dna, n_neg_mts_dna,
    n_pos_scrcol, n_neg_scrcol,
    n_pos_fucol, n_neg_fucol,
    n_pos_survcol, n_neg_survcol,
    n_CRCstageI_scr, n_CRCstageII_scr, n_CRCstageIII_scr, n_CRCstageIV_scr,
    # n_CRCstageI_surv, n_CRCstageII_surv, n_CRCstageIII_surv, n_CRCstageIV_surv,
    n_CRCstageI_sym, n_CRCstageII_sym, n_CRCstageIII_sym, n_CRCstageIV_sym,
    n_CRC_dth, n_compl_dth, n_oc_dth,
    ly,
    ly_crcI_initial, ly_crcII_initial, ly_crcIII_initial, ly_crcIV_initial,
    ly_crcI_contin, ly_crcII_contin, ly_crcIII_contin, ly_crcIV_contin,
    ly_crcI_termcrc, ly_crcII_termcrc, ly_crcIII_termcrc, ly_crcIV_termcrc,
    ly_crcI_termoc, ly_crcII_termoc, ly_crcIII_termoc, ly_crcIV_termoc
  ) #%>%
  # Modified by MTA on 2025/3/4----------------------------#
  # line 36 does not seem to be needed in the analysis below
  
    # mutate(
    #   n_CRCstageI_scr = n_CRCstageI_scr + n_CRCstageI_surv,
    #   n_CRCstageII_scr = n_CRCstageII_scr + n_CRCstageII_surv,
    #   n_CRCstageIII_scr = n_CRCstageIII_scr + n_CRCstageIII_surv,
    #   n_CRCstageIV_scr = n_CRCstageIV_scr + n_CRCstageIV_surv
    # ) %>%
    # select(-n_CRCstageI_surv, -n_CRCstageII_surv, -n_CRCstageIII_surv, -n_CRCstageIV_surv)

  # Perform all computations and sum outcomes

  # Perform all post-processing steps.
  # Note colonoscopy specificity set below.
  year_cea_res <- raw_res %>%
    adjust_for_col_specificity(., col_spec_adj = 0.86) %>%
    add_col_complications() %>%
    inflate_number_of_colonoscopies() %>%
    map_results_to_outcomes(., cea_weights) %>%
    arrange(scen_id, age) %>%
    discount_outcomes(., discount_rates, year_discounting_starts = year_discounting_starts)

  rownames(year_cea_res) <- NULL

  # Sum across years and return results
  cea_res <- year_cea_res %>%
    group_by(scen_id) %>%
    select(-c(year, age)) %>%
    summarise(across(everything(), ~ sum(.x)))

  return(cea_res)

}


process_cea_outcomes_comp <- function(raw_results,
                                      cea_weights,
                                      discount_rates,
                                      year_discounting_starts = 2025) {
      
      compl_vars <- c("GI_serious", "GI_other", "cardiovascular")
      
      raw_res <- raw_results %>% 
            select(scen_id, year, age,
                   n_pos_fit, n_skip_fit, n_neg_fit, 
                   n_pos_blood, n_neg_blood, 
                   n_pos_mts_dna, n_neg_mts_dna,
                   n_pos_scrcol, n_neg_scrcol,
                   n_pos_fucol, n_neg_fucol,
                   n_pos_survcol, n_neg_survcol,
                   n_CRCstageI_scr, n_CRCstageII_scr, n_CRCstageIII_scr, n_CRCstageIV_scr,
                   # n_CRCstageI_surv, n_CRCstageII_surv, n_CRCstageIII_surv, n_CRCstageIV_surv,
                   n_CRCstageI_sym, n_CRCstageII_sym, n_CRCstageIII_sym, n_CRCstageIV_sym,
                   n_CRC_dth, n_compl_dth, n_oc_dth,
                   ly,
                   ly_crcI_initial, ly_crcII_initial, ly_crcIII_initial, ly_crcIV_initial,
                   ly_crcI_contin, ly_crcII_contin, ly_crcIII_contin, ly_crcIV_contin,
                   ly_crcI_termcrc, ly_crcII_termcrc, ly_crcIII_termcrc, ly_crcIV_termcrc,
                   ly_crcI_termoc, ly_crcII_termoc, ly_crcIII_termoc, ly_crcIV_termoc)
      
      # Steps up to and including complications
      year_pre <- raw_res %>%
            adjust_for_col_specificity(., col_spec_adj = 0.86) %>%
            add_col_complications() %>%
            inflate_number_of_colonoscopies()
      
      # Complication counts: event counts, so summed, not discounted
      compl_res <- year_pre %>%
            group_by(scen_id) %>%
            # summarise(across(all_of(compl_vars), ~ sum(.x, na.rm = TRUE)),
            #           .groups = "drop")
            # reframe(complications = rowSums(pick(all_of(compl_vars)), na.rm = TRUE))
            reframe(n_compl = sum(c_across(cols = all_of(compl_vars)), na.rm = TRUE))
      
      year_cea_res <- year_pre %>%
            map_results_to_outcomes(., cea_weights) %>%
            arrange(scen_id, age) %>%
            discount_outcomes(., discount_rates, year_discounting_starts = year_discounting_starts)
      
      rownames(year_cea_res) <- NULL
      
      cea_res <- year_cea_res %>%
            group_by(scen_id) %>%
            select(-c(year, age)) %>%
            summarise(across(everything(), ~ sum(.x))) %>%
            select(-any_of(compl_vars)) %>%        # avoids .x/.y duplicates if they passed through
            left_join(compl_res, by = "scen_id")
      
      return(cea_res)
}

#' Adjusts number of colonoscopies to account for additional polypectomies
#'
#' @param results_df data.frame containing results of colonoscopies
#' @param col_spec_adj Colonoscopy specificity adjustment factor
#' @return data.frame with adjusted colonoscopy numbers
adjust_for_col_specificity <- function(results_df, col_spec_adj = 0.86) {
  results_df %>%
    mutate(
      n_pos_survcol = n_pos_survcol + (1 - col_spec_adj) * n_neg_survcol,
      n_pos_fucol = n_pos_fucol + (1 - col_spec_adj) * n_neg_fucol,
      n_pos_scrcol = n_pos_scrcol + (1 - col_spec_adj) * n_neg_scrcol,
      n_neg_survcol = col_spec_adj * n_neg_survcol,
      n_neg_fucol = col_spec_adj * n_neg_fucol,
      n_neg_scrcol = col_spec_adj * n_neg_scrcol
    )
}

#' Adds Colonoscopy Complication outcomes to data.frame
#'
#' @param results_df data.frame containing results of colonoscopies
#' @return data.frame with added colonoscopy complication outcomes
add_col_complications <- function(results_df) {
  # Calculate complication rates using hard-coded formulas
  complication_rates <- data.frame(age = 0:100) %>%
    mutate(
      GI_serious = 1 / (exp(9.27953 - 0.06105 * age) + 1) -
        1 / (exp(10.78719 - 0.06105 * age) + 1),
      GI_other = 1 / (exp(8.81404 - 0.05903 * age) + 1) -
        1 / (exp(9.61197 - 0.05903 * age) + 1),
      cardiovascular = 1 / (exp(9.09053 - 0.07056 * age) + 1) -
        1 / (exp(9.38297 - 0.07056 * age) + 1)
    )

  # Compute complications and return data.frame
  results_df %>%
    left_join(complication_rates, by = "age") %>%
    mutate(n_pos_col = n_pos_survcol + n_pos_fucol + n_pos_scrcol) %>%
    mutate(
      GI_serious = GI_serious * n_pos_col,
      GI_other = GI_other * n_pos_col,
      cardiovascular = cardiovascular * n_pos_col
    ) %>%
    select(-n_pos_col)
}

#' Inflate number of colonoscopies to account for incomplete colonoscopies
#'
#' @param results_df data.frame containing results of colonoscopies
#' @param col_inflate_rate Inflation rate for number of colonoscopies
#' @return data.frame with inflated number of colonoscopies
inflate_number_of_colonoscopies <- function(results_df, col_inflate_rate = 1.05) {
  results_df %>%
    mutate(
      n_pos_survcol = col_inflate_rate * n_pos_survcol,
      n_pos_fucol = col_inflate_rate * n_pos_fucol,
      n_pos_scrcol = col_inflate_rate * n_pos_scrcol,
      n_neg_survcol = col_inflate_rate * n_neg_survcol,
      n_neg_fucol = col_inflate_rate * n_neg_fucol,
      n_neg_scrcol = col_inflate_rate * n_neg_scrcol
    )
}

#' Discount health and economic outcomes
#'
#' @param outcomes_df data.frame containing one row per run_id * age combination with numeric outcomes
#' @param discount_rates data.frame containing outcome names and corresponding discount rates
#' @param year_discounting_starts The starting year for discounting
#'
#' @return data.frame with outcomes properly discounted
discount_outcomes <- function(outcomes_df, discount_rates, year_discounting_starts) {
  outcomes <- discount_rates$outcome
  other_results_variables <- colnames(outcomes_df)[!(colnames(outcomes_df) %in% outcomes)]

  outcomes_df %>%
    pivot_longer(cols = -all_of(other_results_variables), names_to = "outcome") %>%
    left_join(discount_rates, by = "outcome") %>%
    mutate(discounted_value = value / (1 + discount_rate)^(year - year_discounting_starts)) %>%
    select(-c(value, discount_rate)) %>%
    pivot_wider(id_cols = all_of(other_results_variables), names_from = "outcome", values_from = "discounted_value")
}

#' Map results to outcomes using weights matrix
#'
#' @param results data.frame with intermediary outputs with i rows and j outputs
#' @param weights data.frame with weights for mapping intermediary outputs to outcomes. Must include a pop variable, which is a condition with which the population can be filtered, and contains j * unique(pop) rows and columns for each outcome.
#'
#' @return data.frame with outcomes mapped from intermediary outputs using weights matrix
map_results_to_outcomes <- function(results, weights) {
  populations <- unique(weights$pop)
  outputs <- unique(weights$variable)
  outcomes <- colnames(weights)[!(colnames(weights) %in% c("pop", "type", "subtype", "variable"))]
  other_results_variables <- colnames(results)[!(colnames(results) %in% outputs)]

  # Map results to outcomes for each population defined in the weights object
  full_res <- list()

  for (i in populations) {
    pop_res <- results %>%
      filter(!!rlang::parse_expr(i)) %>%
      select(all_of(outputs)) %>%
      as.matrix()

    pop_weights_df <- weights %>%
      filter(pop == i) %>%
      select(variable, all_of(outcomes)) %>%
      arrange(match(variable, outputs))

    pop_weights <- pop_weights_df %>%
      select(-variable) %>%
      as.matrix()

    stopifnot(all(pop_weights_df$variable == colnames(pop_res)))
    stopifnot(ncol(pop_res) == nrow(pop_weights))

    full_res[[i]] <- pop_res %*% pop_weights %>%
      as.data.frame() %>%
      cbind(results %>%
        filter(!!rlang::parse_expr(i)) %>%
        select(all_of(other_results_variables)))
  }

  # Return list as data.frame
  return(do.call(rbind, full_res))
}
