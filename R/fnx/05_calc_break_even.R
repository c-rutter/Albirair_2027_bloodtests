################################################################################
### Break-even Calculations ####################################################
################################################################################



#' @title A group of functions for detecting the break-even point across scenarios
#'        and calculating a p_uptake value that corresponds to an inputted p_switch
#'        value where pop_metric is equal to 0 (break-even point)
#' @author Mohamed Albirair, MBBS, MPH, PhD; Claude (revisions and refinements)
#' @returns A list of two objects:
#'            1) A matrix showing the unit change in pop_metric corresponding to
#'               a unit change in p_uptake and p_switch, by adh scenario
#'            2) A p_uptake value that corresponds to an inputted p_switch
#'               value where pop_metric is equal to 0 (break-even point)


## Sample values---------------------------------------------------------------#
#' @param dat A dataframe with all p_uptake and p_switch and corresponding 
#'            pop_metric values, by cohort and adherence scenario
#' @param cohort_inpt For specifying the cohort for analysis
#' @param p_switch_inpt For inputting a desired p_switch value
#' @param adh_lvl For specifying the adherence level scenario

sample_prop_value <- function(dat,
                              run_inpt = c("CRC-SPIN", "MISCAN"),
                              cohort_inpt = c(55, 65),
                              adh_lvl = c("min", "max")) {
      
      stopifnot(all(c("run", "cohort", "adh_scen_lab", "p_uptake", "p_switch", "pop_metric") %in% names(dat)))
      
      # For now...
      # if (length(unique(unlist(dat[, "run"]))) > 1) {
      #       stop("Inputted data include observations from more than a single model. Please subset.")
      # }
      
      # If multiple cohorts or adherence levels are provided, run recursively
      if (length(run_inpt) > 1 | length(cohort_inpt) > 1 | length(adh_lvl) > 1) {
            
            # Expand grid of all combinations
            param_grid <- expand.grid(
                  run    = run_inpt,
                  cohort = cohort_inpt,
                  adh    = adh_lvl,
                  stringsAsFactors = FALSE
            )
            
            # Initialize list to store results
            results_list <- list()
            
            # Loop through each combination
            for (i in 1:nrow(param_grid)) {
                  result <- sample_prop_value(
                        dat         = dat,
                        run_inpt    = param_grid$run[i],
                        cohort_inpt = param_grid$cohort[i],
                        adh_lvl     = param_grid$adh[i]
                  )
                  
                  # Convert matrix to data frame and add identifiers
                  result_df           <- as.data.frame(result)
                  result_df$run       <- param_grid$run[i]
                  result_df$cohort    <- param_grid$cohort[i]
                  result_df$adherence <- param_grid$adh[i]
                  result_df$sample_id <- rownames(result)
                  
                  results_list[[i]] <- result_df
            }
            
            # Combine all results
            final_results <- do.call(rbind, results_list)
            rownames(final_results) <- NULL
            
            # Reorder columns for clarity
            final_results <- final_results[, c("run", "cohort", "adherence", "sample_id", 
                                               "p_uptake", "p_switch", "pop_metric")]
            
            return(final_results)
            
      } else {
            
            # Original single combination logic
            ## Sample the first value set
            # Conditions: non-zero tlygp values, with inputted adh scenario and cohort values
            pool_1 <- dat[dat$run == run_inpt &
                                dat$cohort == cohort_inpt & 
                                dat$adh_scen_lab == adh_lvl & 
                                dat$p_uptake != 0 & 
                                dat$p_switch != 0,]
            
            # Check if pool_1 has any rows
            if (nrow(pool_1) == 0) {
                  stop("No data available for the specified cohort and adherence level")
            }
            
            # Sample row number of subsetted data set
            smpl_1 <- sample(x = 1:nrow(pool_1), size = 1)
            # Index p_uptake, p_switch, and corresponding tlygp values
            uptk_1 <- unlist(pool_1[smpl_1, "p_uptake"])
            swch_1 <- unlist(pool_1[smpl_1, "p_switch"])
            lygp_1 <- unlist(pool_1[smpl_1, "pop_metric"])
            
            ## Sample the second value set
            # Additional condition: values different from the first set
            pool_2 <- pool_1[pool_1$p_uptake != uptk_1 & 
                                   pool_1$p_switch != swch_1 &
                                   # pool_1$p_uptake != pool_1$p_switch,]
                                   abs(uptk_1 * pool_1$p_switch - swch_1 * pool_1$p_uptake) > 1e-8, ]
            
            # Check if pool_2 has any rows
            if (nrow(pool_2) == 0) {
                  warning("Could not find a second distinct sample. Returning only first sample.")
                  return(matrix(data = c(uptk_1, swch_1, lygp_1),
                                nrow = 1, ncol = 3,
                                dimnames = list("sample_1",
                                                c("p_uptake", "p_switch", "pop_metric"))))
            }
            
            smpl_2 <- sample(x = 1:nrow(pool_2), size = 1)
            uptk_2 <- unlist(pool_2[smpl_2, "p_uptake"])
            swch_2 <- unlist(pool_2[smpl_2, "p_switch"])
            lygp_2 <- unlist(pool_2[smpl_2, "pop_metric"])
            
            return(matrix(data = c(uptk_1, swch_1, lygp_1,
                                   uptk_2, swch_2, lygp_2),
                          byrow = TRUE, ncol = 3,
                          dimnames = list(c("sample_1", "sample_2"),
                                          c("p_uptake", "p_switch", "pop_metric"))))
      }
}


## Create a vector of parameter values-----------------------------------------#
#' @param dat A dataframe with all p_uptake and p_switch and corresponding 
#'            pop_metric values, by cohort and adherence scenario
#' @param cohort_inpt For specifying the cohort for analysis
#' @param p_switch_inpt For inputting a desired p_switch value
#' @param adh_lvl For specifying the adherence level scenario

create_param_df <- function(dat,
                            run_inpt    = c("CRC-SPIN", "MISCAN"),
                            cohort_inpt = c(55, 65),
                            adh_lvl     = c("min", "max")) {
      
      # If multiple cohorts or adherence levels are provided, run recursively
      if (length(cohort_inpt) > 1 | length(adh_lvl) > 1) {

            # Expand grid of all combinations
            param_grid <- expand.grid(
                  run    = run_inpt,
                  cohort = cohort_inpt,
                  adh    = adh_lvl,
                  stringsAsFactors = FALSE
            )

            # Initialize list to store results
            results_list <- list()

            # Loop through each combination
            for (i in 1:nrow(param_grid)) {
                  result <- create_param_df(
                        dat         = dat,
                        run_inpt    = param_grid$run[i],
                        cohort_inpt = param_grid$cohort[i],
                        adh_lvl     = param_grid$adh[i]
                  )

                  # Convert result to data frame and add identifiers
                  result_df <- data.frame(
                        run       = param_grid$run[i],
                        cohort    = param_grid$cohort[i],
                        adh_lvl   = param_grid$adh[i],
                        start     = result[1],
                        switch    = result[2],
                        row.names = NULL
                  )

                  results_list[[i]] <- result_df
            }

            # Combine all results
            final_results <- do.call(rbind, results_list)
            final_results <- final_results[order(final_results$cohort, final_results$adh_lvl), ]
            final_results <- cbind(metric = unique(dat$metric), final_results)
            rownames(final_results) <- NULL
            
            return(final_results)

      } else {

            # Original single combination logic with improved checks
            ## Checks
            if (!cohort_inpt %in% c(55, 65)) {
                  stop("Please input a valid cohort value: either 55 or 65")
            }

            if (!adh_lvl %in% c("min", "max")) {
                  stop("Please input a valid adherence level: either 'min' or 'max'")
            }

            ## Define scenarios and pull corresponding values
            values <- sample_prop_value(dat,
                                        run_inpt    = run_inpt,
                                        cohort_inpt = cohort_inpt,
                                        adh_lvl     = adh_lvl)

            # Check if values is a matrix (2 samples) or just a single sample
            if (is.matrix(values) && nrow(values) == 2) {
                  # pick any 2 non-0 entries of p_uptake and p_switch
                  a <- values[, 1:2]
                  # pick the corresponding metric value
                  b <- values[, 3]
                  param <- solve(a, b) # calculate param values
            } else {
                  # Handle case where only one sample was returned
                  warning("Only one sample available. Cannot calculate parameters.")
                  param <- c(NA, NA)
            }

            return(param)
      }
}


## Calculate the output metric value based on input parameter values-----------#
#' @param p_uptake Proportion uptake
#' @param p_switch Proportion switch
#' @param param_mtx Parameter matrix
#' @param lab_inpt Parameter matrix labels

calc_metric_val <- function(p_uptake,
                            p_switch,
                            param_mtx,
                            lab_inpt = NULL) {
      
      if (is.data.frame(param_mtx)) {
            param_mtx <- as.matrix(param_mtx)
            labs <- paste(param_mtx[, 1], param_mtx[, 2], param_mtx[, 3], sep = "_")
            
      } else if (is.vector(param_mtx) & !is.null(names(param_mtx))) {
            param_mtx <- t(as.matrix(param_mtx))
            labs <- names(param_mtx)
            
      } else if (is.vector(param_mtx) & is.null(names(param_mtx))) {
            param_mtx <- t(as.matrix(param_mtx))
            labs <- lab_inpt
            
      }
      
      val_vec <- 0L

      for (i in 1:nrow(param_mtx)) {
            a <- as.numeric(param_mtx[i, ncol(param_mtx) - 1])
            b <- as.numeric(param_mtx[i, ncol(param_mtx)])

            val_vec[i] <- a * p_uptake + b * p_switch
            
      }
      
      names(val_vec) <- labs
      return(val_vec)
}


## Calculate the break-even value----------------------------------------------#
#' @param param_mtx Parameter matrix (defined using create_param_df())
#' @param param_value User-defined value of the chosen parameter
#' @param param_type User-defined parameter type: whether switching or uptake
#' @param lab_inpt Parameter matrix labels

calc_break_even <- function(param_mtx,
                            param_value,
                            param_type  = c("switching", "uptake"),
                            lab_inpt = NULL) {
      
      param_type <- match.arg(param_type)
      
      if (is.data.frame(param_mtx)) {
            param_mtx <- as.matrix(param_mtx)
            labs <- data.frame(metric = param_mtx[, 1],
                               run    = param_mtx[, 2],
                               cohort = param_mtx[, 3],
                               adh    = param_mtx[, 4])
            
      } else if (is.vector(param_mtx)) {
            param_mtx <- t(as.matrix(param_mtx))
            labs <- lab_inpt
      }
      
      result_0 <- 0L
      
      for (i in 1:nrow(param_mtx)) {
            
            if (param_type == "switching") {
                  
                  result_0[i] <- uniroot(
                        function(p_uptake) {
                              calc_metric_val(p_uptake,
                                              p_switch  = param_value,
                                              param_mtx = param_mtx[i, ])
                        },
                        interval = c(0, 1))$root
                  
            } else {
                  
                  result_0[i] <- uniroot(
                        function(p_switch) {
                              calc_metric_val(param_value,
                                              p_switch  = p_switch,
                                              param_mtx = param_mtx[i, ])
                        },
                        interval = c(0, 1))$root
            }
      }
      
      result_0 <- cbind(
            labs,
            param_type  = param_type,
            param_value = param_value,
            break_even  = result_0
      )
      
      return(result_0)
}


## Generate collective output--------------------------------------------------#
#' @param param_mtx Parameter matrix (defined using create_param_df())
#' @param param_value User-defined value of the chosen parameter
#' @param param_type User-defined parameter type: whether switching or uptake
#' @param scrn_uptake Cohort-level screening uptake
#' @param weighted A binary variable for reporting weighted results
#' @param round_inpt Rounding digits

calc_trade_off <- function(param_mtx,
                           param_value,
                           param_type  = c("switching", "uptake"),
                           scrn_uptake = 0.7,
                           weighted    = c(TRUE, FALSE),
                           round_inpt  = 3) {
      
      param_type <- match.arg(param_type)
      # weighted    <- match.arg(weighted, c(TRUE, FALSE))
      stopifnot(is.logical(weighted) && length(weighted) == 1)
      
      modif_switch <- if (weighted) scrn_uptake else 1
      modif_uptake <- if (weighted) (1 - scrn_uptake) else 1
      
      out <- calc_break_even(param_mtx,
                             param_type  = param_type,
                             param_value = param_value)
      
      # Recover switching and uptake values regardless of which was the input
      if (param_type == "switching") {
            out$switch <- param_value
            out$uptake <- out$break_even
      } else {
            out$uptake <- param_value
            out$switch <- out$break_even
      }
      
      if (weighted) {
            out$cswitch  <- out$switch * modif_switch
            out$cuptake  <- out$uptake * modif_uptake
      }
      
      out$tradeoff <- round(
            x      = if (weighted) out$cuptake / out$cswitch else out$uptake / out$switch,
            digits = round_inpt
      )
      
      out$ratio <- sapply(out$tradeoff, decimal_to_ratio)
      
      return(out)
}


## Claude (modified)

build_break_even_table <- function(dat,
                                   run_inpt         = c("CRC-SPIN", "MISCAN"),
                                   cohort_inpt      = c(55, 65),
                                   adh_lvl          = c("min", "max"),
                                   higher_is_better = TRUE,
                                   weighted         = TRUE,
                                   scrn_uptake      = 0.7,   # share of cohort already screened (switching pool)
                                   digits           = 3) {
      
      if (length(unique(dat$metric)) > 1) {
            stop("dat contains more than one metric. Please subset to a single metric first.")
      }
      if (!is.numeric(scrn_uptake) || length(scrn_uptake) != 1 ||
          scrn_uptake <= 0 || scrn_uptake >= 1) {
            stop("scrn_uptake must be a single number strictly between 0 and 1.")
      }
      
      # Pool sizes as shares of the total cohort (both 1 if weighting is off)
      w_s <- if (weighted) scrn_uptake     else 1   # switching pool
      w_u <- if (weighted) 1 - scrn_uptake else 1   # uptake pool
      
      grid <- expand.grid(Metric           = unique(dat$metric),
                          Model            = run_inpt,
                          Cohort           = cohort_inpt,
                          Adherence        = adh_lvl,
                          stringsAsFactors = FALSE)
      
      rows <- lapply(seq_len(nrow(grid)), function(i) {
            
            cf <- create_param_df(dat,
                                  run_inpt    = grid$Model[i],
                                  cohort_inpt = grid$Cohort[i],
                                  adh_lvl     = grid$Adherence[i])
            a <- unname(cf[1])   # change in metric per unit of uptake (within uptake pool)
            b <- unname(cf[2])   # change in metric per unit of switching (within switching pool)
            if (!higher_is_better) { a <- -a; b <- -b }
            
            k <- k_w <- value <- value_cohort <- NA_real_
            
            if (anyNA(c(a, b))) {
                  criterion <- "Could not estimate"
                  
            } else if (a * b >= 0) {
                  criterion <- "No break-even (uptake and switching effects have the same sign)"
                  
            } else {
                  k   <- -b / a                        # within-pool tradeoff (decides feasibility)
                  k_w <- -(b / w_s) / (a / w_u)        # cohort-weighted tradeoff
                  
                  if (k <= 1) {
                        value        <- k              # share of the uptake pool
                        value_cohort <- k * w_u        # share of the total cohort
                        criterion    <- if (a > 0) "Min uptake required with 70% switching"
                        else       "Max uptake allowed with 100% switching"
                  } else {
                        value        <- 1 / k          # share of the switching pool
                        value_cohort <- value * w_s    # share of the total cohort
                        criterion    <- if (a > 0) "Max switching allowed with 30% uptake"
                        else       "Min switching required with 100% uptake"
                  }
            }
            
            data.frame(grid[i, ],
                       Tradeoff       = round(k_w, digits),
                       Ratio          = decimal_to_ratio(round(k_w, 2)),
                       Interpretation = criterion,
                       Value          = ifelse(test = weighted,
                                               yes  = scales::label_percent(accuracy = 0.1)(value_cohort),
                                               no   = scales::label_percent(accuracy = 0.1)(value, digits)),
                       row.names      = NULL)
      })
      
      out <- do.call(rbind, rows)
      # if (!weighted) out$Value_cohort <- NULL      # identical to Value_pool when unweighted
      out[order(out$Cohort, out$Adherence, out$Model), ]
}

