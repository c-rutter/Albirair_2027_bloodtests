#' @title Scripts for visualizing projected outcomes--Blood test disssemination
#'        for CRC screening in the US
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
