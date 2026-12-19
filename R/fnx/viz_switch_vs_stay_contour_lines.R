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
            label_input <- scales::label_dollar(accuracy = lab_accuracy)
            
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