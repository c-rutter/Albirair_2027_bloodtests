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
                        # 1. Always keep if test mentions colonoscopy (ignores case/spaces)
                        str_detect(str_to_lower(str_trim(test)), "colonoscopy") ~ TRUE,
                        
                        # 2. For all other tests (including NA), check if fucol_adh matches fucol_inpt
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