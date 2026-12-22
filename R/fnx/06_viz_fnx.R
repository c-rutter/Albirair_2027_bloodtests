################################################################################
### Visualization Functions ####################################################
################################################################################


#' @title A Function to Visualize the Impact of Switching by Prior Modality
#' @author Mohamed Albirair, MBBS, MPH, PhD
#' @param metric_inpt Target outcome metric
#' @param threshold Cutoff value for determining location and color of x-axis labels
#' @param text_x_ltt Correction factor on x-asix location when value < @param threshold
#' @param text_x_gtt Correction factor on x-asix location when value > @param threshold
#' @param text_x_nudge Horizontal position nudge factor to the x-axis label
#' @param text_y_nudge Vertical position nudge factor to the x-axis label
#' @param text_acc_inpt Input for label accuracy
#' @param text_scale_inpt Input for label scale
#' @param xlab_metric Input for x-axis metric type
#' @param xlab_scale Input for x-axis metric scale


viz_switch <- function(metric_inpt,
                       threshold,
                       text_x_ltt,
                       text_x_gtt,
                       text_acc_inpt,
                       text_scale_inpt,
                       xlab_metric,
                       xlab_scale   = 1,
                       # text_x_nudge = 0.01,
                       # text_y_nudge = 0.01,
                       xlab_type    = c("short", "long", "none"),
                       cohort_inpt  = NULL, # c(55, 65),
                       adh_inpt     = c("min", "max"),
                       fucol_inpt   = NULL, # c(0.5, 1),
                       breaks_vec   = waiver(),
                       limits_vec   = NULL,
                       nbreaks_inpt = NULL,
                       aspect_ratio = NULL) {
      
      xlab_type   <- match.arg(xlab_type)
      adh_inpt    <- match.arg(adh_inpt)
      
      # Define text labels based on metric defined
      if (str_detect(string  = metric_inpt,
                     pattern = regex(pattern = "cost|usd", ignore_case = TRUE))) {
            metric_inpt <- "costs"
            lab_fnx     <- scales::label_dollar
            
      } else if (str_detect(string  = metric_inpt,
                            pattern = regex(pattern = "qaly|quality", ignore_case = TRUE))) {
            metric_inpt <- "qaly"
            lab_fnx     <- scales::label_comma
            
      } else if (str_detect(string  = metric_inpt,
                            pattern = regex(pattern = "ly|life|year", ignore_case = TRUE))) {
            metric_inpt <- "ly"
            lab_fnx     <- scales::label_comma
            
      } else {
            stop("Metric is incorrectly defined!")
      }
      
      # Define when to no/include an x-axis title/label
      if (xlab_type == "long") {
            xlab <- paste("Incremental",
                          xlab_metric,
                          "of switching (vs. status quo,",
                          paste0(xlab_scale, ")"))
      } else if (xlab_type == "short") {
            xlab <- paste(xlab_metric,
                          xlab_scale)
      } else if (xlab_type == "none") {
            xlab <- NULL
      } else {
            stop("xlab_type input can either only be long, short or none!")
      }
      
      df <- calc_switch_metric(metric_inpt = metric_inpt) %>%
            filter(adh_scen_lab == adh_inpt)
      
      
      # df <- compare_cohort_scen_metric(metric_inpt = metric_inpt,
      #                                  adh_inpt    = adh_inpt,
      #                                  switch      = TRUE, )
      
      if (!is.null(cohort_inpt)) {
            df <- df %>% filter(cohort %in% cohort_inpt)
      }
      
      if (!is.null(fucol_inpt)) {
            df <- df %>% filter(
                  case_when(
                        # Always keep if test mentions colonoscopy (ignores case/spaces)
                        str_detect(str_to_lower(str_trim(test)), "colonoscopy") ~ TRUE,
                        
                        # For all other tests (including NA), check if fucol_adh matches fucol_inpt
                        TRUE ~ fucol_adh %in% fucol_inpt
                  )
            )
      }
      
      # {{cohort_inpt}}) %>% # to allow inputting cohort_input value
      
      df %>%
            mutate(test_2 = "test") %>%
            ggplot(aes(x = diff_metric, y = test_2, fill = run)) +
            geom_bar(stat = "identity",
                     position = position_dodge2(padding  = 0,
                                                preserve = "single",
                                                reverse  = TRUE)) +
            geom_text(aes(x     = ifelse(test = abs(diff_metric) < abs(threshold),
                                         yes  = diff_metric + text_x_ltt,
                                         no   = diff_metric + text_x_gtt),
                          label = lab_fnx(accuracy = text_acc_inpt,
                                          scale    = text_scale_inpt)(diff_metric),
                          color = ifelse(test = abs(diff_metric) < abs(threshold),
                                         yes  = "b",
                                         no   = "w"),
                          hjust = case_when(diff_metric < 0 & abs(diff_metric) < abs(threshold) ~ "left", # 0
                                            diff_metric < 0 & abs(diff_metric) > abs(threshold) ~ "right", # 1
                                            diff_metric > 0 & abs(diff_metric) < abs(threshold) ~ "right",
                                            diff_metric > 0 & abs(diff_metric) > abs(threshold) ~ "left"),
                          group = run),
                      # https://search.r-project.org/CRAN/refmans/ggpp/html/position_dodgenudge.html
                      position = ggpp::position_dodge2nudge(#x         = text_y_nudge,
                            #y         = text_y_nudge,
                            direction = "split",
                            reverse   = TRUE,
                            padding   = 0,
                            width     = 0.9),
                      size = 4,
                      # color = "white",
                      angle = 0) +
            scale_fill_manual(
                  values = c("CRC-SPIN" = unname(s$crc_output_col["loss_perf_adh"]),
                             "MISCAN"   = unname(s$crc_output_col["loss_imperf_adh"]))
            ) +
            scale_color_manual(values = c("b" = "black", "w" = "white")) +
            scale_x_continuous(name     = xlab,
                               breaks   = breaks_vec,
                               limits   = limits_vec,
                               n.breaks = nbreaks_inpt,
                               labels   = scales::label_comma(scale = text_scale_inpt),
                               sec.axis = dup_axis(name     = xlab,
                                                   breaks   = breaks_vec,
                                                   labels   = scales::label_comma(scale = text_scale_inpt))) +
            facet_grid(test ~ .,
                       switch = "y") +
            theme_caviz +
            labs(y    = NULL,
                 fill = "Microsimulation model:") +
            guides(color = "none") +
            theme(aspect.ratio       = aspect_ratio,
                  legend.position    = "bottom",
                  # legend.direction   = "vertical",
                  legend.title       = element_text(size = 12),
                  legend.text        = element_text(size = 12),
                  panel.grid.major.y = element_blank(),
                  axis.text.y        = element_blank(),
                  # https://stackoverflow.com/questions/40484090/rotate-switched-facet-labels-in-ggplot2-facet-grid
                  strip.text.y.left  = element_text(size = 12, angle = 0, hjust = 1)) # hjust, right align
}

################################################################################

#' @title Visualize Changes in Population-Level, User-Specified Metrics as a 
#'          Function of Percent Switching and Percent New Uptake of Blood Tests
#' @author Mohamed Albirair, MBBS, MPH, PhD
#' @param pop_data Output from selected CISNET-Colon model
#' @param metric_lab 
#' @param contour_vec A user-defined vector of cutoff values for the contour chart
#' @param limits_vec A user-defined vector of 2 values that capture the lower and upper limits of the contour plot legend
#' @param legend_inpt A user-defined legend label
#' @param color_vec A user-defined vector of color values that distinguish the different contour levels
#' @param acc_inpt Level of accuracy for the scale_x/y arguments in ggplot
#' @param barwidth_inpt A user-defined input for the width of color legend boxes
#' @param version The manuscript version captures both weighted and unweighted 
#'                percentages of switching and new uptake, while "presentation" 
#'                only captures unweighted percentages
#' @param alpha_val A user-defined value for transparency level
#' @returns A contour plot showing changes in user-defined, population-level
#'          outcomes as a function of switching and new uptake of blood tests


viz_switch_vs_stay_contour_lines <- function(
            pop_data,
            contour_vec,
            color_vec,
            scrn_uptake   = 0.7,
            legend_inpt   = NULL,
            break_vec     = contour_vec,
            txt_col_inpt  = "black",
            lab_accuracy  = 0.001,
            axis_accuracy = 1,
            barwidth_inpt = 20,
            version       = c("unweighted", "weighted", "both"),
            # brackets      = c("unweighted", "weighted", "both", "none"),
            alpha_val     = 0.75,
            ar_inpt       = 4 / 7) {
      
      version <- match.arg(version)
      
      # Build facet labels
      adh_lab <- as_labeller(c(min = "Imperfect\nscreening\nadherence",
                               max = "Perfect\nscreening\nadherence"))
      
      # Define labels based on metric type
      if (str_detect(string  = unique(pop_data$metric),
                     pattern = regex(pattern = "cost|NMB", ignore_case = TRUE))) {
            label_input <- scales::label_currency(accuracy = lab_accuracy)
            
      } else {
            label_input <- scales::label_comma(accuracy = lab_accuracy)
            
      }
      
      # Define facet orientation based on run and adherence combinations
      if (any(names(pop_data) == "run") & any(names(pop_data) == "adh_scen_lab")) {
            facet <- facet_grid(adh_scen_lab ~ run,
                                labeller = labeller(adh_scen_lab = adh_lab))
            
      } else if (any(names(pop_data) == "run") & all(names(pop_data) != "adh_scen_lab")) {
            facet <- facet_wrap(. ~ run)
            
      } else if (all(names(pop_data) != "run") & any(names(pop_data) == "adh_scen_lab")) {
            facet <- facet_grid(. ~ adh_scen_lab)
            
      } else {
            facet <- NULL
      }
      
      # Ensure that the color (fill) vector is defined
      if (is.null(color_vec)) stop("Define the color vector!")
      
      # Design axes labels based on product target audience
      if (version == "both") {
            
            axis_x <- scale_x_continuous(name   = "Switch (%)",
                                         labels = scales::label_number(scale = 100, accuracy = axis_accuracy),
                                         breaks = seq(0, 1, 0.25),
                                         limits = c(0, 1),
                                         sec.axis = sec_axis(# name      = "Weighted proportion switch to blood test",
                                               transform = ~ . * scrn_uptake,
                                               breaks    = seq(0, 1 * scrn_uptake, length.out = 5),
                                               # limits = c(0, 0.7),
                                               labels    = scales::label_number(scale = 100, accuracy = axis_accuracy)))
            
            axis_y <- scale_y_continuous(name   = "Initiate (%)",
                                         labels = scales::label_number(scale = 100, accuracy = axis_accuracy),
                                         breaks = seq(0, 1, 0.25),
                                         limits = c(0, 1),
                                         sec.axis = sec_axis(# name      = "Weighted proportion\nnew blood test uptake",
                                               transform = ~ . * (1 - scrn_uptake),
                                               breaks    = seq(0, 1 * (1 - scrn_uptake), length.out = 5),
                                               # limits = c(0, 0.3),
                                               labels    = scales::label_number(scale = 100, accuracy = axis_accuracy)))
            
      } else if (version == "weighted") {
            
            axis_x <- scale_x_continuous(name   = "Switch (%)",
                                         labels = scales::label_number(scale = scrn_uptake * 100, accuracy = 1),
                                         breaks = seq(from = 0, to = 1, length.out = scrn_uptake * 10 + 1),
                                         limits = c(0, 1))
            
            axis_y <- scale_y_continuous(name   = "Initiate (%)",
                                         labels = scales::label_number(scale = (1 - scrn_uptake) * 100, accuracy = 1),
                                         breaks = seq(from = 0, to = 1, length.out = (1 - scrn_uptake) * 10 + 1),
                                         limits = c(0, 1))
            
      } else if (version == "unweighted") {
            
            axis_x <- scale_x_continuous(name   = "Switch (%)",
                                         labels = scales::label_number(scale = 100, accuracy = 1),
                                         breaks = seq(0, 1, 0.25),
                                         limits = c(0, 1))
            
            axis_y <- scale_y_continuous(name   = "Initiate (%)",
                                         labels = scales::label_number(scale = 100, accuracy = 1),
                                         breaks = seq(0, 1, 0.25),
                                         limits = c(0, 1))
            
      } else {
            
            stop("Plot design not correctly defined. It can either be: unweighted, weighted, or both")
            
      }
      
      
      # Dual axis labels on the same side--------------------------------------#
      # https://stackoverflow.com/questions/61932994/ggplot2-secondary-axis-on-the-same-side-as-the-primary
      
      # X-axis brackets
      bracket_x1 <- legendry::primitive_bracket(
            key     = legendry::key_range_manual(start = 0,  end = 1,  name = "Unweighted"),
            bracket = "square", # or "curvy", "line", "arrow"
            theme   = theme(axis.text.x.bottom = element_text(angle = 0, vjust = 0.5))
      )
      
      bracket_x2 <- legendry::primitive_bracket(
            key     = legendry::key_range_manual(start = 0, end = 1, name = "Weighted"),
            bracket = "square",
            theme   = theme(axis.text.x.bottom = element_text(angle = 0, vjust = 0.5))
      )
      
      # Second x-axis key
      key_x <- legendry::key_auto()(
            scale_x_continuous(limits = c(0, 1),
                               breaks = seq(0, 1, 0.25),
                               # labels = \(x) x * 30)
                               labels = scales::label_comma(accuracy = 0.1, scale = scrn_uptake * 100))
      )
      
      # Y-axis brackets
      bracket_y1 <- legendry::primitive_bracket(
            key     = legendry::key_range_manual(start = 0,  end = 1,  name = "Unweighted"),
            bracket = "square", # or "curvy", "line", "arrow"
            theme   = theme(axis.text.y.left = element_text(angle = 90, hjust = 0.5))
      )
      
      bracket_y2 <- legendry::primitive_bracket(
            key     = legendry::key_range_manual(start = 0, end = 1, name = "Weighted"),
            bracket = "square",
            theme   = theme(axis.text.y.left = element_text(angle = 90, hjust = 0.5))
      )
      
      # Second y-axis key
      key_y <- legendry::key_auto()(
            scale_y_continuous(limits = c(0, 1),
                               breaks = seq(0, 1, 0.25),
                               # labels = \(x) x * 30)
                               labels = scales::label_comma(accuracy = 0.1, scale = 30))
      )
      
      
      # Run the visualization code---------------------------------------------#
      pop_data %>% 
            ggplot(aes(x = p_switch, y = p_uptake, z = pop_metric)) +
            metR::geom_contour_fill(mapping = aes(z = pop_metric),
                                    breaks  = contour_vec,
                                    na.fill = TRUE,
                                    alpha   = alpha_val) +
            
            # https://stackoverflow.com/questions/75506136/labeling-contour-lines-in-r-using-metr-with-gratia-or-ggplot2
            geomtextpath::geom_textcontour(mapping = aes(z     = pop_metric,
                                                         label = after_stat(label_input(level))),
                                           breaks  = break_vec,
                                           color   = txt_col_inpt) +
            
            binned_scale(aesthetics = "fill",
                         # scale_name = "stepsn",
                         palette    = function(x) color_vec,
                         breaks     = contour_vec,
                         limits     = range(contour_vec),
                         labels     = label_input,
                         name       = legend_inpt,
                         guide      = guide_colorsteps(even.steps     = TRUE,
                                                       show.limits    = FALSE,
                                                       title.position = "top",
                                                       barwidth       = barwidth_inpt,
                                                       barheight      = 1)
            ) +
            
            
            # guides(fill = guide_colorsteps(direction = "horizontal",
            #                                barwidth = unit(1.5 * par("pin")[1], "cm"), # multiplier: DeepSeek!
            #                                title.position = "top",
            #                                # title = "test",
            #                                show.limits = TRUE)) +
            
            # contour_col +
            facet +
            axis_x +
            axis_y +
            
            theme_caviz +
            theme(aspect.ratio          = ar_inpt,
                  axis.text.y           = element_text(margin = margin(r = 3, unit = "pt")),
                  strip.background      = element_blank(),
                  strip.text.y          = element_blank(),
                  strip.placement       = "outside", # Place titles outside plot
                  # https://stackoverflow.com/questions/41010050/how-to-align-the-legend-title-to-the-middle-of-legend-box-in-ggplot2
                  legend.title          = element_text(size = 10, hjust = 0.5), # 'hjust' to align legend title to the middle of legend box
                  # legend.title.align    = 0.5, # align legend title to the middle of legend box
                  legend.position       = "none",  #"bottom",
                  # legend.justification  = "center",
                  strip.text.y.right    = element_text(size = 12, angle = 0),
                  # axis.text.x           = element_text(angle = 90, vjust = 0.5, hjust = 1),
                  plot.caption.position = "plot",
                  plot.caption          = element_text(hjust = 1),
            ) +
            
            # For dual-axis labels on the same side
            # https://stackoverflow.com/questions/61932994/ggplot2-secondary-axis-on-the-same-side-as-the-primary
            # guides(
            #       x = legendry::compose_stack(
            #             legendry::compose_stack("axis",
            #                                     # legendry::primitive_title("Per subgroup"),
            #                                     # bracket_x1,
            #                                     theme = legendry::theme_guide(spacing = unit(0, "pt"))),
            #             legendry::compose_stack(legendry::guide_axis_base(key = key_x),
            #                                     # legendry::primitive_title("Per cohort"),
            #                                     bracket_x2,
            #                                     theme = legendry::theme_guide(spacing = unit(0, "pt"),
            #                                                                   title   = element_text(hjust = 0.5, angle = 0))),
            #             title = "Switch (%)",
            #             position = "bottom",
            #             theme = legendry::theme_guide(spacing = unit(10, "pt")),
            #       ),
            # 
            #       y = legendry::compose_stack(
            #             legendry::compose_stack("axis",
            #                                     # legendry::primitive_title("Per subgroup"),
            #                                     # bracket_y1,
            #                                     theme = legendry::theme_guide(spacing = unit(0, "pt"))),
            #             legendry::compose_stack(legendry::guide_axis_base(key = key_y),
            #                                     # legendry::primitive_title("Per cohort"),
            #                                     bracket_y2,
            #                                     theme = legendry::theme_guide(spacing = unit(0, "pt"),
            #                                                                   title   = element_text(vjust = 0.5, angle = 90))),
            #             title = "Initiate (%)",
            #             position = "left",
            #             theme = legendry::theme_guide(spacing = unit(10, "pt"))
            #       )
            # ) +
            theme_recursive(axis.line.x  = element_blank(),
                            axis.ticks.x = element_blank())
}

################################################################################

#' @title Scripts for visualizing ranges of all projected outcomes
#'          Blood test disssemination for CRC screening in the US
#' @author Mohamed Albirair, MBBS, MPH, PhD


create_neg_range <- function(dset) {
      
      grp_vars <- c("scen_cat", "metric", "cohort", "run", "test", "placeholder", "adh")
      if ("test" %!in% names(dset)) grp_vars <- setdiff(grp_vars, "test")
      
      dset %>% 
            pivot_wider(id_cols     = all_of(grp_vars),
                        names_from  = limit,
                        values_from = scale_change) %>% 
            unite(col = "cohort_adh", cohort, adh, remove = FALSE) %>% 
            mutate(cohort_adh = factor(cohort_adh,
                                       levels = c("55 YO cohort_Perfect",
                                                  "55 YO cohort_Imperfect",
                                                  "65 YO cohort_Perfect",
                                                  "65 YO cohort_Imperfect"),
                                       labels = c("55 perfect", "55 imperfect",
                                                  "65 perfect", "65 imperfect"))) %>% 
            filter(min < 0) %>% 
            mutate(max     = ifelse(max < 0, max, 0)) %>% 
            mutate(col_var = recode_values(cohort_adh,
                                           "55 perfect"   ~ "a",
                                           "55 imperfect" ~ "b",
                                           "65 perfect"   ~ "c",
                                           "65 imperfect" ~ "d"))
}


create_pos_range <- function(dset) {
      
      grp_vars <- c("scen_cat", "metric", "cohort", "run", "test", "placeholder", "adh")
      if ("test" %!in% names(dset)) grp_vars <- setdiff(grp_vars, "test")
      
      dset %>% 
            pivot_wider(id_cols     = all_of(grp_vars),
                        names_from  = limit,
                        values_from = scale_change) %>% 
            unite(col = "cohort_adh", cohort, adh, remove = FALSE) %>% 
            mutate(cohort_adh = factor(cohort_adh,
                                       levels = c("55 YO cohort_Perfect",
                                                  "55 YO cohort_Imperfect",
                                                  "65 YO cohort_Perfect",
                                                  "65 YO cohort_Imperfect"),
                                       labels = c("55 perfect", "55 imperfect",
                                                  "65 perfect", "65 imperfect"))) %>% 
            filter(max > 0) %>% 
            mutate(min     = ifelse(min > 0, min, 0),
                   col_var = case_when(cohort_adh == "55 perfect" & 
                                             metric == "Cost"                   ~ "a",
                                       cohort_adh == "55 imperfect" & 
                                             metric == "Cost"                   ~ "b",
                                       cohort_adh == "65 perfect" & 
                                             metric == "Cost"                   ~ "c",
                                       cohort_adh == "65 imperfect" & 
                                             metric == "Cost"                   ~ "d",
                                       cohort_adh == "55 perfect" & 
                                             metric != "Cost"                   ~ "e",
                                       cohort_adh == "55 imperfect" & 
                                             metric != "Cost"                   ~ "f",
                                       cohort_adh == "65 perfect" & 
                                             metric != "Cost"                   ~ "g",
                                       cohort_adh == "65 imperfect" & 
                                             metric != "Cost"                   ~ "h"))
}


#------------------------------------------------------------------------------#

viz_metric_ranges <- function(trgt_grp = c("switch", "cohort", "both", "ranges"),
                              step = 0.01) {   # vertical spacing between slots; tune with linewidth
      
      trgt_grp <- match.arg(trgt_grp)
      
      if (trgt_grp == "switch") {
            dset     <- all_ranges_list$switch
            row_vars <- c("metric", "test")
      } else if (trgt_grp == "cohort") {
            dset     <- all_ranges_list$cohort
            row_vars <- "metric"
      } else if (trgt_grp == "both") {
            dset     <- all_ranges_list_both
            row_vars <- c("scen_cat", "metric", "test")
      } else if (trgt_grp == "ranges") {
            dset     <- all_ranges_list_both
            row_vars <- c("scen_cat", "metric")
      }
      
      # One fixed y position per slot, shared by ALL layers (slot 0 = top)
      prep <- function(x) {
            x %>%
                  mutate(metric = factor(metric,
                                         levels = c("QALYG", "Cost", "NMB"),
                                         labels = c("QALYG°", "\u0394USD", "NMB")),
                         # slot   = (match(as.character(col_var), letters[1:8]) - 1) %% 4,
                         # y_pos  = (1.5 - slot) * step,
                         star   = cohort_adh == "55 perfect")
      }
      
      neg_range <- prep(create_neg_range(dset = dset))
      pos_range <- prep(create_pos_range(dset = dset))
      
      #------------------------------------------------------------------------#
      panel_vars <- c(row_vars, "run")
      
      slot_map <- bind_rows(neg_range, pos_range) %>%
            mutate(slot_raw = (match(as.character(col_var), letters[1:8]) - 1) %% 4) %>%
            distinct(across(all_of(c(panel_vars, "slot_raw")))) %>%
            group_by(across(all_of(panel_vars))) %>%
            mutate(n_slots = n(),
                   slot    = dense_rank(slot_raw),
                   y_pos   = ((n_slots + 1) / 2 - slot) * step) %>%
            ungroup() %>%
            # select(all_of(panel_vars), slot_raw, y_pos) %>% 
            select(all_of(panel_vars), slot_raw, y_pos, n_slots)
      
      blank_df <- slot_map %>%
            distinct(across(all_of(c(panel_vars, "n_slots")))) %>%
            mutate(lo = -n_slots * step / 2,
                   hi =  n_slots * step / 2)
      
      add_ypos <- function(x) {
            x %>%
                  mutate(slot_raw = (match(as.character(col_var), letters[1:8]) - 1) %% 4) %>%
                  left_join(slot_map, by = c(panel_vars, "slot_raw"))
      }
      
      neg_range <- add_ypos(neg_range)
      pos_range <- add_ypos(pos_range)
      #------------------------------------------------------------------------#
      
      points_layer <- list()
      
      if (trgt_grp %in% c("switch", "both")) {
            keep_pts <- function(d) d %>%
                  filter(test == "Colonoscopy" |
                               (scen_cat == "Switching only\n(prior screening only)" &
                                      adh == "Perfect"))
            
            points_layer <- list(
                  geom_point(data = keep_pts(neg_range),
                             aes(x = min, y = y_pos, col = col_var),
                             size = 2.5, shape = 13, alpha = 0.75),
                  geom_point(data = keep_pts(pos_range),
                             aes(x = max, y = y_pos, col = col_var),
                             size = 2.5, shape = 13, alpha = 0.75),
                  geom_text(data = neg_range %>%
                                  filter(metric != "Cost",
                                         scen_cat == "Switching only\n(prior screening only)",
                                         star),
                            aes(x = min - 750, y = y_pos),
                            label = "★", vjust = 0.20, color = "gray50")
            )
      }
      
      pal <- c("a" = "#DE6E4B", "b" = "#FBCEB1", "c" = "#7B4A2D", "d" = "#C4977A",
               "e" = "#3EB766", "f" = "#96D4AA", "g" = "#28666E", "h" = "#7C9885")
      
      pad <- 0.25   # empty space above/below, in slot units
      
      ggplot() +
            geom_blank(data = blank_df, aes(y = lo)) +
            geom_blank(data = blank_df, aes(y = hi)) +
            points_layer +
            geom_linerange(data = neg_range,
                           aes(xmin = min, xmax = max, y = y_pos, col = col_var),
                           linewidth = 3.2, alpha = 0.75) +
            geom_linerange(data = pos_range,
                           aes(xmin = min, xmax = max, y = y_pos, col = col_var),
                           linewidth = 3.2, alpha = 0.75) +
            geom_text(data = pos_range %>% filter(star),
                      aes(x = ifelse(test = scen_cat == "Switching only\n(prior screening only)",
                                     yes  = max + 750,
                                     no   = max + 500), #max + 500,
                          y = y_pos),
                      label = "★", vjust = 0.20, color = "gray50") +
            geom_vline(xintercept = 0, linetype = 2, color = "#8B5A00") +
            geom_vline(xintercept = 0, linetype = 2, color = "#8B5A00") + 
            scale_x_continuous(name     = "Incremental difference (from the status quo, in thousands)",
                               limits   = c(-6e3, 6e3),
                               breaks   = seq(-6e3, 6e3, 2e3),
                               labels   = scales::label_comma(scale = 1 / 1e3),
                               sec.axis = dup_axis(name = NULL)) +
            scale_y_continuous(limits = c(-1, 1) * (2 + pad) * step,
                               expand = c(0, 0),
                               breaks = 0, minor_breaks = NULL) +
            scale_color_manual(breaks = c("a", "b", "c", "d", "e", "f", "g", "h"),
                               labels = c(rep(x = "", times = 4),
                                          rep(x = "",   times = 4)),
                               values = c("a" = "#DE6E4B", # 55 perf unfav
                                          "b" = "#FBCEB1", # 55 imperf unfav
                                          "c" = "#7B4A2D", # 65 perf unfav
                                          "d" = "#C4977A", # 65 imperf unfav
                                          "e" = "#3EB766", # 55 perf fav
                                          "f" = "#96D4AA", # 55 imperf fav
                                          "g" = "#28666E", # 65 perf fav
                                          "h" = "#7C9885")) +
            scale_fill_manual(values = pal, guide = "none") +
            
            ggh4x::facet_nested(
                  # https://teunbrand.github.io/ggh4x/articles/Facets.html#nested-facets
                  rows      = vars(!!!syms(row_vars)),
                  cols      = vars(run),
                  nest_line = element_blank(), # element_line(linetype = 1, linewidth = 0.5), # 
                  solo_line = TRUE,
                  switch    = "y",
                  scales = "free_y",
                  space = "free_y",
                  strip     = ggh4x::strip_nested(size = "variable") # free strip sizes
            ) +
            labs(y = NULL,
                 color = NULL,
                 caption = "°All metrics are reported per person, except QALYG is per 100,000 persons") +
            guides(color = guide_legend(nrow         = 2,
                                        byrow        = FALSE,
                                        override.aes = list(size = 2))) +
            theme_caviz +
            theme(#aspect.ratio         = 1 / 7,
                  axis.text.x          = element_text(size = 10),
                  axis.title.x         = element_text(size = 10),
                  axis.title.x.bottom  = element_text(size = 10),
                  strip.text.x         = element_text(size = 10),
                  axis.ticks.x         = element_line(linewidth = 0.5),
                  axis.line.x          = element_line(color = "black"),
                  legend.position      = "none",
                  strip.placement      = "outside",
                  plot.caption         = element_text(size = 8, face = "italic", hjust = 0.5),
                  panel.spacing.x      = unit(2, "lines"),
                  panel.spacing.y      = unit(0.05, "in"),
                  # panel.grid.major.y = element_blank(),
                  strip.text.y.left    = element_blank() # First remove existing
            ) +
            # https://stackoverflow.com/questions/40484090/rotate-switched-facet-labels-in-ggplot2-facet-grid
            theme(strip.text.y         = element_text(size = 9, angle = 0, hjust = 1),
                  strip.text.y.left    = element_text(size = 9, angle = 0, hjust = 1),
                  axis.text.y          = element_blank(),
                  ggh4x.facet.nestline = element_line(linetype = 1, linewidth = 0.5))
      
}
