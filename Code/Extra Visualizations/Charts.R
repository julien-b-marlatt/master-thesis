install.packages("ggpattern")
library(ggpattern)
library(ggtext)

#prediction_contributions_data_simple <- read.csv("prediction_contributions_data_simple.csv", check.names = FALSE)

# 1. Filter + bar order (pairs removed) --------------------------------------
bar_order <- c("G1 mono", "G2 mono", "L1 mono", "L2 mono",
               "G1 dom",  "G2 dom",  "L1 dom",  "L2 dom",
               "Cent")

grp_of <- function(x) case_when(grepl(" mono$", x) ~ 1,
                                grepl(" dom$",  x) ~ 2,
                                x == "Cent"        ~ 3)

# ----------------------------------------------------------------------------

bar_order <- c("G1 mono", "G2 mono", "L1 mono", "L2 mono",
               "G1 dom",  "G2 dom",  "L1 dom",  "L2 dom",
               "G1-G2", "G1-L1", "G1-L2", "G2-L1", "G2-L2", "L1-L2",
               "Cent")

# Group index for each community type: 1 = mono, 2 = dom, 3 = pairs, 4 = Cent
grp_of <- function(x) case_when(grepl(" mono$", x) ~ 1,
                                grepl(" dom$",  x) ~ 2,
                                x == "Cent"        ~ 4,
                                TRUE               ~ 3)

# ----------------------------------------------------------------------------

dat.low <- prediction_contributions_data_simple %>%
  filter(TREAT == "Low", DENS == "High", bar_labs %in% bar_order) %>%
  mutate(Year = factor(YEARN))

# 2. Spacer levels between community types ----------------------------------
x_levels <- c(bar_order[1:4],  "gap1",
              bar_order[5:8],  "gap2",
              bar_order[9:14], "gap3",
              bar_order[15])

spacers.low <- dat.low %>%
  distinct(Year, bar_labs) %>%
  mutate(grp = grp_of(bar_labs)) %>%
  distinct(Year, grp) %>%
  arrange(Year, grp) %>%
  group_by(Year) %>%
  filter(row_number() < n()) %>%
  ungroup() %>%
  transmute(Year, bar_labs = factor(paste0("gap", grp), levels = x_levels),
            identity = 0)

# 3. One row per bar: identity, interaction, and the overlay's extent --------
bar_data.low <- dat.low %>%
  dplyr::select(Year, bar_labs, effect_type, effect) %>%
  pivot_wider(names_from = effect_type, values_from = effect) %>%
  rename(identity = `Identity effects`, interaction = `Interaction effects`) %>%
  mutate(bar_labs = factor(bar_labs, levels = x_levels),
         total    = identity + interaction,
         ymin     = pmin(identity, total),   # overlay runs from identity top ...
         ymax     = pmax(identity, total))   # ... to net total (up or down)

identity_data.low <- bind_rows(bar_data.low %>% 
                                 dplyr::select(Year, bar_labs, identity), spacers.low)

# 4. Error-bar data: one row per bar ----------------------------------------
err_data.low <- dat.low %>%
  distinct(Year, bar_labs, .Pred, .Lower, .Upper) %>%
  mutate(bar_labs = factor(bar_labs, levels = x_levels))

# 5. Reference lines: best and average monoculture per year -------------------
data_hline.low <- dat.low %>%
  filter(PLOT_TYPE == "Monoculture") %>%
  group_by(Year) %>%
  summarise(hline = max(.Pred), .groups = "drop") %>%
  mutate(label = "Best monoculture")

data_hline.low.avg <- dat.low %>%
  filter(PLOT_TYPE == "Monoculture") %>%
  group_by(Year) %>%
  summarise(hline = mean(.Pred), .groups = "drop") %>%
  mutate(label = "Average monoculture")

# 6. Colours -----------------------------------------------------------------
effect_colors <- c("Identity effects"    = "#525252",
                   "Interaction effects" = "#5BC800")
negative_color <- "red"

bar_pos.low <- bar_data.low %>% filter(interaction >= 0)
bar_neg.low <- bar_data.low %>% filter(interaction <  0)

# 7. Plot --------------------------------------------------------------------
ggplot() +
  geom_col(data = identity_data.low,
           aes(x = bar_labs, y = identity, fill = "Identity effects"),
           width = 0.9) +
  
  # positive interaction: solid green on top of the identity bar
  geom_tile(data = bar_pos.low,
            aes(x = bar_labs, y = (ymin + ymax) / 2, height = ymax - ymin,
                fill = "Interaction effects"),
            width = 0.9) +
  
  # negative interaction: red diagonal stripes over a transparent background
  geom_tile_pattern(data = bar_neg.low,
                    aes(x = bar_labs, y = (ymin + ymax) / 2, height = ymax - ymin,
                        pattern = "Negative interaction effect"),
                    width = 0.9,
                    fill = NA, colour = NA,
                    pattern_fill   = negative_color,
                    pattern_fill2  = "transparent",
                    pattern_colour = NA,
                    pattern_angle   = 30,
                    pattern_density = 0.5,
                    pattern_spacing = 0.03) +
  
  geom_errorbar(data = err_data.low,
                aes(x = bar_labs, ymin = .Lower, ymax = .Upper),
                width = 0.3) +
  geom_hline(data = data_hline.low,
             aes(yintercept = hline, color = label, linetype = label)) +
  geom_hline(data = data_hline.low.avg,
             aes(yintercept = hline, color = label, linetype = label)) +
  facet_grid(~Year, scales = "free_x", space = "free_x",
             labeller = label_both) +
  scale_x_discrete(labels = function(x) ifelse(grepl("^gap", x), "", x),
                   na.translate = FALSE) +
  scale_fill_manual(values = effect_colors,
                    limits = c("Identity effects", "Interaction effects"),
                    name   = "Contribution") +
  scale_pattern_manual(values = c("Negative interaction effect" = "stripe"),
                       name = NULL) +                 # stripe entry, directly under Contribution
  scale_color_manual(values = c("Best monoculture"    = "red",
                                "Average monoculture" = "blue2"),
                     name = "Reference") +
  scale_linetype_manual(values = c("Best monoculture"    = "dashed",
                                   "Average monoculture" = "dotted"),
                        name = "Reference") +
  labs(x = "Communities", y = "Predicted annual biomass yield", title = "Treatment: Low Cutting Frequency") +
  guides(fill = guide_legend(order = 1), 
         pattern = guide_legend(order = 2), 
         color = guide_legend(order = 3), 
         linetype = guide_legend(order = 3)) +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        axis.text = element_text(color = "black", face = "bold"),
        axis.title = element_text(color = "black", face = "bold", size = 11),
        panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.5),
        strip.background = element_rect(colour = "black", fill = NA)) +
  scale_y_continuous(limits = c(0, 7), breaks = seq(0, 7, by = 1))

##################
## TREAT = HIGH ##
##################

# 1. Filter + bar order (pairs removed) --------------------------------------
bar_order <- c("G1 mono", "G2 mono", "L1 mono", "L2 mono",
               "G1 dom",  "G2 dom",  "L1 dom",  "L2 dom",
               "Cent")

grp_of <- function(x) case_when(grepl(" mono$", x) ~ 1,
                                grepl(" dom$",  x) ~ 2,
                                x == "Cent"        ~ 3)

dat.high <- prediction_contributions_data_simple %>%
  filter(TREAT == "High", DENS == "High", bar_labs %in% bar_order) %>%
  mutate(Year = factor(YEARN))

# 2. Spacer levels between community types ----------------------------------
x_levels <- c(bar_order[1:4], "gap1",
              bar_order[5:8], "gap2",
              bar_order[9])

spacers.high <- dat.high %>%
  distinct(Year, bar_labs) %>%
  mutate(grp = grp_of(bar_labs)) %>%
  distinct(Year, grp) %>%
  arrange(Year, grp) %>%
  group_by(Year) %>%
  filter(row_number() < n()) %>%
  ungroup() %>%
  transmute(Year, bar_labs = factor(paste0("gap", grp), levels = x_levels),
            identity = 0)

# 3. One row per bar: identity, interaction, and the overlay's extent --------
bar_data.high <- dat.high %>%
  dplyr::select(Year, bar_labs, effect_type, effect) %>%
  pivot_wider(names_from = effect_type, values_from = effect) %>%
  rename(identity = `Identity effects`, interaction = `Interaction effects`) %>%
  mutate(bar_labs = factor(bar_labs, levels = x_levels),
         total    = identity + interaction,
         ymin     = pmin(identity, total),   # overlay runs from identity top ...
         ymax     = pmax(identity, total))   # ... to net total (up or down)

identity_data.high <- bind_rows(bar_data.high %>% 
                             dplyr::select(Year, bar_labs, identity), spacers.high)

# 4. Error-bar data: one row per bar ----------------------------------------
err_data.high <- dat.high %>%
  distinct(Year, bar_labs, .Pred, .Lower, .Upper) %>%
  mutate(bar_labs = factor(bar_labs, levels = x_levels))

# 5. Reference lines: best monoculture per year ------------------------------
data_hline.high <- dat.high %>%
  filter(PLOT_TYPE == "Monoculture") %>%
  group_by(Year) %>%
  summarise(hline = max(.Pred), .groups = "drop") %>%
  mutate(label = "Best monoculture")

data_hline.high.avg <- dat.high %>%
  filter(PLOT_TYPE == "Monoculture") %>%
  group_by(Year) %>%
  summarise(hline = mean(.Pred), .groups = "drop") %>%
  mutate(label = "Average monoculture")

# 6. Colours -----------------------------------------------------------------
effect_colors <- c("Identity effects"    = "#525252",
                   "Interaction effects" = "#5BC800")
negative_color <- "red"

bar_pos.high <- bar_data.high %>% filter(interaction >= 0)
bar_neg.high <- bar_data.high %>% filter(interaction <  0)

# 7. Plot --------------------------------------------------------------------
ggplot() +
  geom_col(data = identity_data.high,
           aes(x = bar_labs, y = identity, fill = "Identity effects"),
           width = 0.9) +
  
  # positive interaction: solid green on top of the identity bar
  geom_tile(data = bar_pos.high,
            aes(x = bar_labs, y = (ymin + ymax) / 2, height = ymax - ymin,
                fill = "Interaction effects"),
            width = 0.9) +
  
  # negative interaction: red diagonal stripes over a transparent background
  geom_tile_pattern(data = bar_neg.high,
                    aes(x = bar_labs, y = (ymin + ymax) / 2, height = ymax - ymin,
                        pattern = "Negative interaction effect"),
                    width = 0.9,
                    fill = NA, colour = NA,
                    pattern_fill   = negative_color,
                    pattern_fill2  = "transparent",
                    pattern_colour = NA,
                    pattern_angle   = 30,
                    pattern_density = 0.5,
                    pattern_spacing = 0.03) +
  
  geom_errorbar(data = err_data.high,
                aes(x = bar_labs, ymin = .Lower, ymax = .Upper),
                width = 0.3) +
  geom_hline(data = data_hline.high,
             aes(yintercept = hline, color = label, linetype = label)) +
  geom_hline(data = data_hline.high.avg,
             aes(yintercept = hline, color = label, linetype = label)) +
  facet_grid(~Year, scales = "free_x", space = "free_x",
             labeller = label_both) +
  scale_x_discrete(labels = function(x) ifelse(grepl("^gap", x), "", x),
                   na.translate = FALSE) +
  scale_fill_manual(values = effect_colors,
                    limits = c("Identity effects", "Interaction effects"),
                    name   = "Contribution") +
  scale_pattern_manual(values = c("Negative interaction effect" = "stripe"),
                       name = NULL) +                 # stripe entry, directly under Contribution
  scale_color_manual(values = c("Best monoculture"    = "red",
                                "Average monoculture" = "blue2"),
                     name = "Reference") +
  scale_linetype_manual(values = c("Best monoculture"    = "dashed",
                                   "Average monoculture" = "dotted"),
                        name = "Reference") +
  labs(x = "Communities", 
       y = "Predicted annual biomass yield",
       title = "Treatment: High Cutting Frequency") +
  guides(fill = guide_legend(order = 1), 
         pattern = guide_legend(order = 2), 
         color = guide_legend(order = 3), 
         linetype = guide_legend(order = 3)) +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        axis.text = element_text(color = "black", face = "bold"),
        axis.title = element_text(color = "black", face = "bold", size = 11),
        panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.5),
        strip.background = element_rect(colour = "black", fill = NA)) +
  scale_y_continuous(limits = c(0, 7), breaks = seq(0, 7, by = 1))


###################################
###### BOTH TREAT // YEAR 1 #######
###################################

# 1. Filter + bar order (pairs removed) --------------------------------------
bar_order <- c("G1 mono", "G2 mono", "L1 mono", "L2 mono",
               "G1 dom",  "G2 dom",  "L1 dom",  "L2 dom",
               "G1-G2", "G1-L1", "G1-L2", "G2-L1", "G2-L2", "L1-L2",
               "Cent")

# Group index for each community type: 1 = mono, 2 = dom, 3 = pairs, 4 = Cent
grp_of <- function(x) case_when(grepl(" mono$", x) ~ 1,
                                grepl(" dom$",  x) ~ 2,
                                x == "Cent"        ~ 4,
                                TRUE               ~ 3)


# dat <- prediction_contributions_data_simple %>%
#   filter(DENS == "High", bar_labs %in% bar_order) %>%
#   mutate(Year = factor(YEARN))

dat <- prediction_contributions_data_simple %>%
  filter(YEARN == 1, DENS == "High", bar_labs %in% bar_order) %>%
  mutate(Year = factor(YEARN))

# 2. Spacer levels between community types ----------------------------------

grp_of <- function(x) case_when(grepl(" mono$", x) ~ 1,
                                grepl(" dom$",  x) ~ 2,
                                x == "Cent"        ~ 4,
                                TRUE               ~ 3)

View(spacers)
spacers <- dat %>%
  distinct(TREAT, bar_labs) %>%
  mutate(grp = grp_of(bar_labs)) %>%
  distinct(TREAT, grp) %>%
  arrange(TREAT, grp) %>%
  group_by(TREAT) %>%
  filter(row_number() < n()) %>%
  ungroup() %>%
  transmute(TREAT, bar_labs = factor(paste0("gap", grp), levels = x_levels),
            identity = 0)

# 3. One row per bar: identity, interaction, and the overlay's extent --------
bar_data <- dat %>%
  dplyr::select(Year, TREAT, bar_labs, effect_type, effect) %>%
  pivot_wider(names_from = effect_type, values_from = effect) %>%
  rename(identity = `Identity effects`, interaction = `Interaction effects`) %>%
  mutate(bar_labs = factor(bar_labs, levels = x_levels),
         total    = identity + interaction,
         ymin     = pmin(identity, total),   # overlay runs from identity top ...
         ymax     = pmax(identity, total))   # ... to net total (up or down)

identity_data <- bind_rows(bar_data %>%
                                 dplyr::select(Year, TREAT, bar_labs, identity), 
                           spacers)

# identity_data <- bar_data %>% 
#                     dplyr::select(Year, TREAT, bar_labs, identity)

# 4. Error-bar data: one row per bar ----------------------------------------
err_data <- dat %>%
  distinct(Year, TREAT, bar_labs, .Pred, .Lower, .Upper) %>%
  mutate(bar_labs = factor(bar_labs, levels = x_levels))

err_data <- dat %>%
  distinct(Year, TREAT, bar_labs, .Pred, .Lower, .Upper)

# 5. Reference lines: best and average monoculture per year -------------------
data_hline <- dat %>%
  filter(PLOT_TYPE == "Monoculture") %>%
  group_by(TREAT) %>%
  summarise(hline = max(.Pred), .groups = "drop") %>%
  mutate(label = "Best monoculture")

data_hline.avg <- dat %>%
  filter(PLOT_TYPE == "Monoculture") %>%
  group_by(TREAT) %>%
  summarise(hline = mean(.Pred), .groups = "drop") %>%
  mutate(label = "Average monoculture")

# 6. Colours -----------------------------------------------------------------
effect_colors <- c("Identity effects"    = "#525252",
                   "Interaction effects" = "#5BC800")
negative_color <- "red"

bar_pos <- bar_data %>% filter(interaction >= 0)
bar_neg <- bar_data %>% filter(interaction <  0)

# 7. Plot --------------------------------------------------------------------
ggplot() +
  geom_col(data = identity_data,
           aes(x = bar_labs, y = identity, fill = "Identity effects"),
           width = 0.9) +
  
  # positive interaction: solid green on top of the identity bar
  geom_tile(data = bar_pos,
            aes(x = bar_labs, y = (ymin + ymax) / 2, height = ymax - ymin,
                fill = "Interaction effects"),
            width = 0.9) +
  
  # negative interaction: red diagonal stripes over a transparent background
  geom_tile_pattern(data = bar_neg,
                    aes(x = bar_labs, y = (ymin + ymax) / 2, height = ymax - ymin,
                        pattern = "Negative interaction effect"),
                    width = 0.9,
                    fill = NA, colour = NA,
                    pattern_fill   = negative_color,
                    pattern_fill2  = "transparent",
                    pattern_colour = NA,
                    pattern_angle   = 30,
                    pattern_density = 0.5,
                    pattern_spacing = 0.03) +
  
  geom_errorbar(data = err_data,
                aes(x = bar_labs, ymin = .Lower, ymax = .Upper),
                width = 0.3) +
  geom_hline(data = data_hline,
             aes(yintercept = hline, color = label, linetype = label)) +
  geom_hline(data = data_hline.avg,
             aes(yintercept = hline, color = label, linetype = label)) +
  facet_grid(~TREAT, scales = "free_x", space = "free_x",
             labeller = label_both) +
  scale_x_discrete(labels = function(x) ifelse(grepl("^gap", x), "", x),
                   na.translate = FALSE) +
  scale_fill_manual(values = effect_colors,
                    limits = c("Identity effects", "Interaction effects"),
                    name   = "Contribution") +
  scale_pattern_manual(values = c("Negative interaction effect" = "stripe"),
                       name = NULL) +                 # stripe entry, directly under Contribution
  scale_color_manual(values = c("Best monoculture"    = "red",
                                "Average monoculture" = "blue2"),
                     name = "Reference") +
  scale_linetype_manual(values = c("Best monoculture"    = "dashed",
                                   "Average monoculture" = "dotted"),
                        name = "Reference") +
  labs(x = "Communities", y = "Predicted annual biomass yield", title = "Year 1") +
  guides(fill = guide_legend(order = 1), 
         pattern = guide_legend(order = 2), 
         color = guide_legend(order = 3), 
         linetype = guide_legend(order = 3)) +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        axis.text = element_text(color = "black", face = "bold"),
        axis.title = element_text(color = "black", face = "bold", size = 11),
        panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.5),
        strip.background = element_rect(colour = "black", fill = NA)) +
  scale_y_continuous(limits = c(0, 7), breaks = seq(0, 7, by = 1))


###################################
###### BOTH TREAT // YEAR 1 #######
###################################

# 1. Filter + bar order (pairs removed) --------------------------------------
bar_order <- c("G1 mono", "G2 mono", "L1 mono", "L2 mono",
               "G1 dom",  "G2 dom",  "L1 dom",  "L2 dom",
               "G1-G2", "G1-L1", "G1-L2", "G2-L1", "G2-L2", "L1-L2",
               "Cent")

# Group index for each community type: 1 = mono, 2 = dom, 3 = pairs, 4 = Cent
grp_of <- function(x) case_when(grepl(" mono$", x) ~ 1,
                                grepl(" dom$",  x) ~ 2,
                                x == "Cent"        ~ 4,
                                TRUE               ~ 3)


# dat <- prediction_contributions_data_simple %>%
#   filter(DENS == "High", bar_labs %in% bar_order) %>%
#   mutate(Year = factor(YEARN))

dat <- prediction_contributions_data_simple %>%
  filter(YEARN == 1, DENS == "High", bar_labs %in% bar_order) %>%
  mutate(Year = factor(YEARN))

# 2. Spacer levels between community types ----------------------------------

grp_of <- function(x) case_when(grepl(" mono$", x) ~ 1,
                                grepl(" dom$",  x) ~ 2,
                                x == "Cent"        ~ 4,
                                TRUE               ~ 3)

View(spacers)
spacers <- dat %>%
  distinct(TREAT, bar_labs) %>%
  mutate(grp = grp_of(bar_labs)) %>%
  distinct(TREAT, grp) %>%
  arrange(TREAT, grp) %>%
  group_by(TREAT) %>%
  filter(row_number() < n()) %>%
  ungroup() %>%
  transmute(TREAT, bar_labs = factor(paste0("gap", grp), levels = x_levels),
            identity = 0)

# 3. One row per bar: identity, interaction, and the overlay's extent --------
bar_data <- dat %>%
  dplyr::select(Year, TREAT, bar_labs, effect_type, effect) %>%
  pivot_wider(names_from = effect_type, values_from = effect) %>%
  rename(identity = `Identity effects`, interaction = `Interaction effects`) %>%
  mutate(bar_labs = factor(bar_labs, levels = x_levels),
         total    = identity + interaction,
         ymin     = pmin(identity, total),   # overlay runs from identity top ...
         ymax     = pmax(identity, total))   # ... to net total (up or down)

identity_data <- bind_rows(bar_data %>%
                             dplyr::select(Year, TREAT, bar_labs, identity), 
                           spacers)

# identity_data <- bar_data %>% 
#                     dplyr::select(Year, TREAT, bar_labs, identity)

# 4. Error-bar data: one row per bar ----------------------------------------
err_data <- dat %>%
  distinct(Year, TREAT, bar_labs, .Pred, .Lower, .Upper) %>%
  mutate(bar_labs = factor(bar_labs, levels = x_levels))

err_data <- dat %>%
  distinct(Year, TREAT, bar_labs, .Pred, .Lower, .Upper)

# 5. Reference lines: best and average monoculture per year -------------------
data_hline <- dat %>%
  filter(PLOT_TYPE == "Monoculture") %>%
  group_by(TREAT) %>%
  summarise(hline = max(.Pred), .groups = "drop") %>%
  mutate(label = "Best monoculture")

data_hline.avg <- dat %>%
  filter(PLOT_TYPE == "Monoculture") %>%
  group_by(TREAT) %>%
  summarise(hline = mean(.Pred), .groups = "drop") %>%
  mutate(label = "Average monoculture")

# 6. Colours -----------------------------------------------------------------
effect_colors <- c("Identity effects"    = "#525252",
                   "Interaction effects" = "#5BC800")
negative_color <- "red"

bar_pos <- bar_data %>% filter(interaction >= 0)
bar_neg <- bar_data %>% filter(interaction <  0)

# 7. Plot --------------------------------------------------------------------
g1 <- ggplot() +
  geom_col(data = identity_data,
           aes(x = bar_labs, y = identity, fill = "Identity effects"),
           width = 0.9) +
  
  # positive interaction: solid green on top of the identity bar
  geom_tile(data = bar_pos,
            aes(x = bar_labs, y = (ymin + ymax) / 2, height = ymax - ymin,
                fill = "Interaction effects"),
            width = 0.9) +
  
  # negative interaction: red diagonal stripes over a transparent background
  geom_tile_pattern(data = bar_neg,
                    aes(x = bar_labs, y = (ymin + ymax) / 2, height = ymax - ymin,
                        pattern = "Negative interaction effect"),
                    width = 0.9,
                    fill = NA, colour = NA,
                    pattern_fill   = negative_color,
                    pattern_fill2  = "transparent",
                    pattern_colour = NA,
                    pattern_angle   = 30,
                    pattern_density = 0.5,
                    pattern_spacing = 0.03) +
  
  geom_errorbar(data = err_data,
                aes(x = bar_labs, ymin = .Lower, ymax = .Upper),
                width = 0.3) +
  geom_hline(data = data_hline,
             aes(yintercept = hline, color = label, linetype = label)) +
  geom_hline(data = data_hline.avg,
             aes(yintercept = hline, color = label, linetype = label)) +
  facet_grid(~TREAT, scales = "free_x", space = "free_x",
             labeller = labeller(TREAT = custom_labels)) +
  scale_x_discrete(labels = function(x) ifelse(grepl("^gap", x), "", x),
                   na.translate = FALSE) +
  scale_fill_manual(values = effect_colors,
                    limits = c("Identity effects", "Interaction effects"),
                    name   = "Contribution") +
  scale_pattern_manual(values = c("Negative interaction effect" = "stripe"),
                       name = NULL) +                 # stripe entry, directly under Contribution
  scale_color_manual(values = c("Best monoculture"    = "blue",
                                "Average monoculture" = "blue4"),
                     name = "Reference") +
  scale_linetype_manual(values = c("Best monoculture"    = "dashed",
                                   "Average monoculture" = "dotted"),
                        name = "Reference") +
  labs(x = NULL, y = "**Predicted Biomass Yield (t ha<sup>-1</sup>)**<br>**Year 1**") +
  guides(fill = guide_legend(order = 1, nrow = 1), 
         pattern = guide_legend(order = 2, nrow = 1), 
         color = guide_legend(order = 3, nrow = 1), 
         linetype = guide_legend(order = 3, nrow = 1)) +
  theme_classic() +
  theme(#axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        #axis.text = element_text(color = "black", face = "bold"),
        axis.text.x = element_blank(),
        axis.title = element_text(color = "black", face = "bold", size = 11),
        axis.title.y = element_markdown(),
        panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.5),
        strip.background = element_rect(colour = "black", fill = NA),
        legend.position = "top",
        legend.title = element_text(color = "black", face = "bold", size = 11),
        legend.text = element_text(color = "black", size = 10)) +
  scale_y_continuous(limits = c(0, 7), breaks = seq(0, 7, by = 1))

###################################
###### BOTH TREAT // YEAR 2 #######
###################################

# 1. Filter + bar order (pairs removed) --------------------------------------
# bar_order <- c("G1 mono", "G2 mono", "L1 mono", "L2 mono",
#                "G1 dom",  "G2 dom",  "L1 dom",  "L2 dom",
#                "G1-G2", "G1-L1", "G1-L2", "G2-L1", "G2-L2", "L1-L2",
#                "Cent")
# 
# # Group index for each community type: 1 = mono, 2 = dom, 3 = pairs, 4 = Cent
# grp_of <- function(x) case_when(grepl(" mono$", x) ~ 1,
#                                 grepl(" dom$",  x) ~ 2,
#                                 x == "Cent"        ~ 4,
#                                 TRUE               ~ 3)


# dat <- prediction_contributions_data_simple %>%
#   filter(DENS == "High", bar_labs %in% bar_order) %>%
#   mutate(Year = factor(YEARN))

dat_2 <- prediction_contributions_data_simple %>%
  filter(YEARN == 2, DENS == "High", bar_labs %in% bar_order) %>%
  mutate(Year = factor(YEARN))

# 2. Spacer levels between community types ----------------------------------

# grp_of <- function(x) case_when(grepl(" mono$", x) ~ 1,
#                                 grepl(" dom$",  x) ~ 2,
#                                 x == "Cent"        ~ 4,
#                                 TRUE               ~ 3)


spacers_2 <- dat_2 %>%
  distinct(TREAT, bar_labs) %>%
  mutate(grp = grp_of(bar_labs)) %>%
  distinct(TREAT, grp) %>%
  arrange(TREAT, grp) %>%
  group_by(TREAT) %>%
  filter(row_number() < n()) %>%
  ungroup() %>%
  transmute(TREAT, bar_labs = factor(paste0("gap", grp), levels = x_levels),
            identity = 0)

# 3. One row per bar: identity, interaction, and the overlay's extent --------
bar_data_2 <- dat_2 %>%
  dplyr::select(Year, TREAT, bar_labs, effect_type, effect) %>%
  pivot_wider(names_from = effect_type, values_from = effect) %>%
  rename(identity = `Identity effects`, interaction = `Interaction effects`) %>%
  mutate(bar_labs = factor(bar_labs, levels = x_levels),
         total    = identity + interaction,
         ymin     = pmin(identity, total),   # overlay runs from identity top ...
         ymax     = pmax(identity, total))   # ... to net total (up or down)

identity_data_2 <- bind_rows(bar_data_2 %>%
                             dplyr::select(Year, TREAT, bar_labs, identity), 
                           spacers_2)

# identity_data <- bar_data %>% 
#                     dplyr::select(Year, TREAT, bar_labs, identity)

# 4. Error-bar data: one row per bar ----------------------------------------
err_data_2 <- dat_2 %>%
  distinct(Year, TREAT, bar_labs, .Pred, .Lower, .Upper) %>%
  mutate(bar_labs = factor(bar_labs, levels = x_levels))

# err_data <- dat %>%
#   distinct(Year, TREAT, bar_labs, .Pred, .Lower, .Upper)

# 5. Reference lines: best and average monoculture per year -------------------
data_hline_2 <- dat_2 %>%
  filter(PLOT_TYPE == "Monoculture") %>%
  group_by(TREAT) %>%
  summarise(hline = max(.Pred), .groups = "drop") %>%
  mutate(label = "Best monoculture")

data_hline.avg_2 <- dat_2 %>%
  filter(PLOT_TYPE == "Monoculture") %>%
  group_by(TREAT) %>%
  summarise(hline = mean(.Pred), .groups = "drop") %>%
  mutate(label = "Average monoculture")

# 6. Colours -----------------------------------------------------------------
# effect_colors <- c("Identity effects"    = "#525252",
#                    "Interaction effects" = "#5BC800")
# negative_color <- "red"
 
bar_pos_2 <- bar_data_2 %>% filter(interaction >= 0)
bar_neg_2 <- bar_data_2 %>% filter(interaction <  0)

# 7. Plot --------------------------------------------------------------------
g2 <- ggplot() +
  geom_col(data = identity_data_2,
           aes(x = bar_labs, y = identity, fill = "Identity effects"),
           width = 0.9) +
  
  # positive interaction: solid green on top of the identity bar
  geom_tile(data = bar_pos_2,
            aes(x = bar_labs, y = (ymin + ymax) / 2, height = ymax - ymin,
                fill = "Interaction effects"),
            width = 0.9) +
  
  # negative interaction: red diagonal stripes over a transparent background
  geom_tile_pattern(data = bar_neg_2,
                    aes(x = bar_labs, y = (ymin + ymax) / 2, height = ymax - ymin,
                        pattern = "Negative interaction effect"),
                    width = 0.9,
                    fill = NA, colour = NA,
                    pattern_fill   = negative_color,
                    pattern_fill2  = "transparent",
                    pattern_colour = NA,
                    pattern_angle   = 30,
                    pattern_density = 0.5,
                    pattern_spacing = 0.03) +
  
  geom_errorbar(data = err_data_2,
                aes(x = bar_labs, ymin = .Lower, ymax = .Upper),
                width = 0.3) +
  geom_hline(data = data_hline_2,
             aes(yintercept = hline, color = label, linetype = label)) +
  geom_hline(data = data_hline.avg_2,
             aes(yintercept = hline, color = label, linetype = label)) +
  facet_grid(~TREAT, scales = "free_x", space = "free_x") +
  scale_x_discrete(labels = function(x) ifelse(grepl("^gap", x), "", x),
                   na.translate = FALSE) +
  scale_fill_manual(values = effect_colors,
                    limits = c("Identity effects", "Interaction effects"),
                    name   = "Contribution") +
  scale_pattern_manual(values = c("Negative interaction effect" = "stripe"),
                       name = NULL) +                 # stripe entry, directly under Contribution
  scale_color_manual(values = c("Best monoculture"    = "blue",
                                "Average monoculture" = "blue4"),
                     name = "Reference") +
  scale_linetype_manual(values = c("Best monoculture"    = "dashed",
                                   "Average monoculture" = "dotted"),
                        name = "Reference") +
  labs(x = NULL, y = "**Predicted Biomass Yield (t ha<sup>-1</sup>)**<br>**Year 2**") +
  guides(fill = guide_legend(order = 1), 
         pattern = guide_legend(order = 2), 
         color = guide_legend(order = 3), 
         linetype = guide_legend(order = 3)) +
  theme_classic() +
  theme(#axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        #axis.text = element_text(color = "black", face = "bold"),
        axis.text.x = element_blank(),
        axis.title = element_text(color = "black", face = "bold", size = 11),
        axis.title.y = element_markdown(),
        panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.5),
        strip.background = element_rect(colour = "black", fill = NA),
        legend.position = "none",
        strip.text = element_blank()) +
  scale_y_continuous(limits = c(0, 7), breaks = seq(0, 7, by = 1))

###################################
###### BOTH TREAT // YEAR 3 #######
###################################

# 1. Filter + bar order (pairs removed) --------------------------------------
# bar_order <- c("G1 mono", "G2 mono", "L1 mono", "L2 mono",
#                "G1 dom",  "G2 dom",  "L1 dom",  "L2 dom",
#                "G1-G2", "G1-L1", "G1-L2", "G2-L1", "G2-L2", "L1-L2",
#                "Cent")
# 
# # Group index for each community type: 1 = mono, 2 = dom, 3 = pairs, 4 = Cent
# grp_of <- function(x) case_when(grepl(" mono$", x) ~ 1,
#                                 grepl(" dom$",  x) ~ 2,
#                                 x == "Cent"        ~ 4,
#                                 TRUE               ~ 3)


# dat <- prediction_contributions_data_simple %>%
#   filter(DENS == "High", bar_labs %in% bar_order) %>%
#   mutate(Year = factor(YEARN))

dat_3 <- prediction_contributions_data_simple %>%
  filter(YEARN == 3, DENS == "High", bar_labs %in% bar_order) %>%
  mutate(Year = factor(YEARN))

# 2. Spacer levels between community types ----------------------------------

# grp_of <- function(x) case_when(grepl(" mono$", x) ~ 1,
#                                 grepl(" dom$",  x) ~ 2,
#                                 x == "Cent"        ~ 4,
#                                 TRUE               ~ 3)


spacers_3 <- dat_3 %>%
  distinct(TREAT, bar_labs) %>%
  mutate(grp = grp_of(bar_labs)) %>%
  distinct(TREAT, grp) %>%
  arrange(TREAT, grp) %>%
  group_by(TREAT) %>%
  filter(row_number() < n()) %>%
  ungroup() %>%
  transmute(TREAT, bar_labs = factor(paste0("gap", grp), levels = x_levels),
            identity = 0)

# 3. One row per bar: identity, interaction, and the overlay's extent --------
bar_data_3 <- dat_3 %>%
  dplyr::select(Year, TREAT, bar_labs, effect_type, effect) %>%
  pivot_wider(names_from = effect_type, values_from = effect) %>%
  rename(identity = `Identity effects`, interaction = `Interaction effects`) %>%
  mutate(bar_labs = factor(bar_labs, levels = x_levels),
         total    = identity + interaction,
         ymin     = pmin(identity, total),   # overlay runs from identity top ...
         ymax     = pmax(identity, total))   # ... to net total (up or down)

identity_data_3 <- bind_rows(bar_data_3 %>%
                               dplyr::select(Year, TREAT, bar_labs, identity), 
                             spacers_3)

# identity_data <- bar_data %>% 
#                     dplyr::select(Year, TREAT, bar_labs, identity)

# 4. Error-bar data: one row per bar ----------------------------------------
err_data_3 <- dat_3 %>%
  distinct(Year, TREAT, bar_labs, .Pred, .Lower, .Upper) %>%
  mutate(bar_labs = factor(bar_labs, levels = x_levels))

# err_data <- dat %>%
#   distinct(Year, TREAT, bar_labs, .Pred, .Lower, .Upper)

# 5. Reference lines: best and average monoculture per year -------------------
data_hline_3 <- dat_3 %>%
  filter(PLOT_TYPE == "Monoculture") %>%
  group_by(TREAT) %>%
  summarise(hline = max(.Pred), .groups = "drop") %>%
  mutate(label = "Best monoculture")

data_hline.avg_3 <- dat_3 %>%
  filter(PLOT_TYPE == "Monoculture") %>%
  group_by(TREAT) %>%
  summarise(hline = mean(.Pred), .groups = "drop") %>%
  mutate(label = "Average monoculture")

# 6. Colours -----------------------------------------------------------------
# effect_colors <- c("Identity effects"    = "#525252",
#                    "Interaction effects" = "#5BC800")
# negative_color <- "red"

bar_pos_3 <- bar_data_3 %>% filter(interaction >= 0)
bar_neg_3 <- bar_data_3 %>% filter(interaction <  0)

# 7. Plot --------------------------------------------------------------------
g3 <- ggplot() +
  geom_col(data = identity_data_3,
           aes(x = bar_labs, y = identity, fill = "Identity effects"),
           width = 0.9) +
  
  # positive interaction: solid green on top of the identity bar
  geom_tile(data = bar_pos_3,
            aes(x = bar_labs, y = (ymin + ymax) / 2, height = ymax - ymin,
                fill = "Interaction effects"),
            width = 0.9) +
  
  # negative interaction: red diagonal stripes over a transparent background
  geom_tile_pattern(data = bar_neg_3,
                    aes(x = bar_labs, y = (ymin + ymax) / 2, height = ymax - ymin,
                        pattern = "Negative interaction effect"),
                    width = 0.9,
                    fill = NA, colour = NA,
                    pattern_fill   = negative_color,
                    pattern_fill2  = "transparent",
                    pattern_colour = NA,
                    pattern_angle   = 30,
                    pattern_density = 0.5,
                    pattern_spacing = 0.03) +
  
  geom_errorbar(data = err_data_3,
                aes(x = bar_labs, ymin = .Lower, ymax = .Upper),
                width = 0.3) +
  geom_hline(data = data_hline_3,
             aes(yintercept = hline, color = label, linetype = label)) +
  geom_hline(data = data_hline.avg_3,
             aes(yintercept = hline, color = label, linetype = label)) +
  facet_grid(~TREAT, scales = "free_x", space = "free_x") +
  scale_x_discrete(labels = function(x) ifelse(grepl("^gap", x), "", x),
                   na.translate = FALSE) +
  scale_fill_manual(values = effect_colors,
                    limits = c("Identity effects", "Interaction effects"),
                    name   = "Contribution") +
  scale_pattern_manual(values = c("Negative interaction effect" = "stripe"),
                       name = NULL) +                 # stripe entry, directly under Contribution
  scale_color_manual(values = c("Best monoculture"    = "blue",
                                "Average monoculture" = "blue4"),
                     name = "Reference") +
  scale_linetype_manual(values = c("Best monoculture"    = "dashed",
                                   "Average monoculture" = "dotted"),
                        name = "Reference") +
  labs(x = "Communities", y = "**Predicted Biomass Yield (t ha<sup>-1</sup>)**<br>**Year 3**") +
  guides(fill = guide_legend(order = 1), 
         pattern = guide_legend(order = 2), 
         color = guide_legend(order = 3), 
         linetype = guide_legend(order = 3)) +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        axis.text = element_text(color = "black", face = "bold"),
        axis.title = element_text(color = "black", face = "bold", size = 11),
        axis.title.y = element_markdown(),
        panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.5),
        strip.background = element_rect(colour = "black", fill = NA),
        legend.position = "none",
        strip.text = element_blank()) +
  scale_y_continuous(limits = c(0, 7), breaks = seq(0, 7, by = 1))

######################
##### BUILD PLOT #####
######################

grid.arrange(g1, g2, g3, nrow = 3)

custom_labels <- c(
  "Low" = "Low Cutting Frequency",
  "High" = "High Cutting Frequency"
)


######################
##### 3 YEARS #####
######################


View(dat_all)

dat_all <- prediction_contributions_data_simple.all %>%
  filter(DENS == "High", bar_labs %in% bar_order) %>%
  group_by(PLOT, TREAT, effect_type) %>%
  mutate(total_pred = sum(.Pred),
         total_lower = sum(.Lower),
         total_upper = sum(.Upper),
         Year = factor(YEARN))

# 2. Spacer levels between community types ----------------------------------

# grp_of <- function(x) case_when(grepl(" mono$", x) ~ 1,
#                                 grepl(" dom$",  x) ~ 2,
#                                 x == "Cent"        ~ 4,
#                                 TRUE               ~ 3)


spacers_all <- dat_all %>%
  distinct(TREAT, bar_labs) %>%
  mutate(grp = grp_of(bar_labs)) %>%
  distinct(TREAT, grp) %>%
  arrange(TREAT, grp) %>%
  group_by(TREAT) %>%
  filter(row_number() < n()) %>%
  ungroup() %>%
  transmute(TREAT, bar_labs = factor(paste0("gap", grp), levels = x_levels),
            identity = 0)

# 3. One row per bar: identity, interaction, and the overlay's extent --------
#View(bar_data_all)

bar_data_all <- dat_all %>%
  dplyr::select(PLOT, Year, TREAT, bar_labs, effect_type, effect) %>%
  pivot_wider(names_from = effect_type, values_from = effect) %>%
  rename(identity = `Identity effects`, interaction = `Interaction effects`) %>%
  mutate(bar_labs = factor(bar_labs, levels = x_levels),
         total    = identity + interaction,
         ymin     = pmin(identity, total),   # overlay runs from identity top ...
         ymax     = pmax(identity, total))   # ... to net total (up or down)

identity_data_all <- bind_rows(bar_data_all %>%
                               dplyr::select(PLOT, Year, TREAT, bar_labs, identity) %>% 
                               distinct(PLOT, .keep_all = T),
                             spacers_all)

# identity_data <- bar_data %>% 
#                     dplyr::select(Year, TREAT, bar_labs, identity)

# 4. Error-bar data: one row per bar ----------------------------------------
err_data_all <- dat_all %>%
  distinct(Year, TREAT, bar_labs, total_pred, total_lower, total_upper) %>%
  mutate(bar_labs = factor(bar_labs, levels = x_levels))

# err_data <- dat %>%
#   distinct(Year, TREAT, bar_labs, .Pred, .Lower, .Upper)

# 5. Reference lines: best and average monoculture per year -------------------
data_hline_all <- dat_all %>%
  filter(PLOT_TYPE == "Monoculture") %>%
  group_by(TREAT) %>%
  summarise(hline = max(total_pred), .groups = "drop") %>%
  mutate(label = "Best monoculture")

data_hline.avg_all <- dat_all %>%
  filter(PLOT_TYPE == "Monoculture") %>%
  group_by(TREAT) %>%
  summarise(hline = mean(total_pred), .groups = "drop") %>%
  mutate(label = "Average monoculture")

# 6. Colours -----------------------------------------------------------------
# effect_colors <- c("Identity effects"    = "#525252",
#                    "Interaction effects" = "#5BC800")
# negative_color <- "red"

bar_pos_all <- bar_data_all %>% filter(interaction >= 0)
bar_neg_all <- bar_data_all %>% filter(interaction <  0)

# 7. Plot --------------------------------------------------------------------
ggplot() +
  geom_col(data = identity_data_all,
           aes(x = bar_labs, y = identity, fill = "Identity effects"),
           width = 0.9) +
  
  # positive interaction: solid green on top of the identity bar
  geom_tile(data = bar_pos_all,
            aes(x = bar_labs, y = (ymin + ymax) / 2, height = ymax - ymin,
                fill = "Interaction effects"),
            width = 0.9) +
  
  # negative interaction: red diagonal stripes over a transparent background
  geom_tile_pattern(data = bar_neg_all,
                    aes(x = bar_labs, y = (ymin + ymax) / 2, height = ymax - ymin,
                        pattern = "Negative interaction effect"),
                    width = 0.9,
                    fill = NA, colour = NA,
                    pattern_fill   = negative_color,
                    pattern_fill2  = "transparent",
                    pattern_colour = NA,
                    pattern_angle   = 30,
                    pattern_density = 0.5,
                    pattern_spacing = 0.03) +
  
  geom_errorbar(data = err_data_all,
                aes(x = bar_labs, ymin = total_lower, ymax = total_upper),
                width = 0.3) +
  geom_hline(data = data_hline_all,
             aes(yintercept = hline, color = label, linetype = label)) +
  geom_hline(data = data_hline.avg_all,
             aes(yintercept = hline, color = label, linetype = label)) +
  facet_grid(~TREAT, scales = "free_x", space = "free_x") +
  scale_x_discrete(labels = function(x) ifelse(grepl("^gap", x), "", x),
                   na.translate = FALSE) +
  scale_fill_manual(values = effect_colors,
                    limits = c("Identity effects", "Interaction effects"),
                    name   = "Contribution") +
  scale_pattern_manual(values = c("Negative interaction effect" = "stripe"),
                       name = NULL) +                 # stripe entry, directly under Contribution
  scale_color_manual(values = c("Best monoculture"    = "blue",
                                "Average monoculture" = "blue4"),
                     name = "Reference") +
  scale_linetype_manual(values = c("Best monoculture"    = "dashed",
                                   "Average monoculture" = "dotted"),
                        name = "Reference") +
  labs(x = "Communities", y = "**Predicted Biomass Yield (t ha<sup>-1</sup>)**<br>**Years 1-3**") +
  guides(fill = guide_legend(order = 1), 
         pattern = guide_legend(order = 2), 
         color = guide_legend(order = 3), 
         linetype = guide_legend(order = 3)) +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        axis.text = element_text(color = "black", face = "bold"),
        axis.title = element_text(color = "black", face = "bold", size = 11),
        axis.title.y = element_markdown(),
        panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.5),
        strip.background = element_rect(colour = "black", fill = NA),
        #legend.position = "none",
        #strip.text = element_blank())
        )
  #scale_y_continuous(limits = c(0, 7), breaks = seq(0, 7, by = 1))







#################
##### SCRAP #####
#################

# ---- Settings ---------------------------------------------------------------
treatments <- c("Low", "High")   # facet panels
dens       <- "High"
years      <- 1:3                # years summed
n          <- 18                 # lattice resolution (20 -> steps of 0.05, 1771 compositions)
az         <- 35                 # view rotation around the vertical axis (degrees)
el         <- 25                 # view elevation (degrees)
shell_only <- FALSE              # TRUE = only the four outer faces (one species absent)

# ---- Prediction from the DI model coefficients ------------------------------
b <- coef(m.DI.UN)

get_coef <- function(nm) {
  v <- unname(b[nm])
  if (is.na(v)) stop("Coefficient not found: ", nm)
  v
}

pred_DI <- function(G1, G2, L1, L2, yr, trt, dens) {
  tr <- function(term) get_coef(paste0("YEARN", yr, ":TREAT", trt, ":", term))
  yo <- function(term) get_coef(paste0("YEARN", yr, ":", term))
  G1 * tr("G1") + G2 * tr("G2") + L1 * tr("L1") + L2 * tr("L2") +
    G1 * G2 * tr("G1:G2") + G1 * L1 * tr("G1:L1") +
    G1 * L2 * tr("G1:L2") + G2 * L1 * tr("G2:L1") +
    G2 * L2 * yo("G2:L2") + L1 * L2 * yo("L1:L2") +
    if (dens == "Low") tr("DENSLow") else 0
}

pred_total <- function(G1, G2, L1, L2, trt, dens, years) {
  Reduce(`+`, lapply(years, function(yr) pred_DI(G1, G2, L1, L2, yr, trt, dens)))
}

# ---- Lattice of compositions (proportions sum to 1) -------------------------
lattice <- expand_grid(i = 0:n, j = 0:n, k = 0:n) %>%
  filter(i + j + k <= n) %>%
  mutate(G1 = i / n, G2 = j / n, L1 = k / n, L2 = (n - i - j - k) / n)

if (shell_only) lattice <- lattice %>% filter(pmin(G1, G2, L1, L2) == 0)

# ---- Tetrahedron geometry and view projection -------------------------------
V <- rbind(G1 = c( 1,  1,  1),
           G2 = c( 1, -1, -1),
           L1 = c(-1,  1, -1),
           L2 = c(-1, -1,  1))            # corners of a regular tetrahedron

a <- az * pi / 180; e <- el * pi / 180
cam <- c(cos(e) * cos(a), cos(e) * sin(a), sin(e))   # direction toward the camera
rgt <- c(-sin(a), cos(a), 0)                         # screen right
up  <- c(-sin(e) * cos(a), -sin(e) * sin(a), cos(e)) # screen up

project <- function(P) {                             # P: n x 3 matrix of 3D points
  data.frame(X = drop(P %*% rgt), Y = drop(P %*% up), depth = drop(P %*% cam))
}

pts3d <- as.matrix(lattice[, c("G1", "G2", "L1", "L2")]) %*% V
lattice <- bind_cols(lattice, project(pts3d))

# ---- Yield for every composition and treatment ------------------------------
cloud <- bind_rows(lapply(treatments, function(trt) {
  lattice %>%
    mutate(TREAT = factor(trt, levels = treatments),
           yield = pred_total(G1, G2, L1, L2, trt, dens, years))
})) %>%
  arrange(depth)                                     # far to near: nearer points drawn last

# ---- Edges and corner labels ------------------------------------------------
vp <- project(V)
vp$species <- rownames(V)

edges <- as.data.frame(t(combn(1:4, 2))) %>%
  transmute(x = vp$X[V1], y = vp$Y[V1], xend = vp$X[V2], yend = vp$Y[V2])

labels <- vp %>% mutate(X = X * 1.15, Y = Y * 1.15)   # push labels slightly outside the corners

# ---- Colour scale shared across panels --------------------------------------
lims <- range(cloud$yield)
lims <- c(floor(lims[1]), ceiling(lims[2]))

# ---- Plot ------------------------------------------------------------------
ggplot() +
  geom_segment(data = edges, aes(x = x, y = y, xend = xend, yend = yend),
               colour = "grey35", linewidth = 0.4) +
  geom_point(data = cloud, aes(x = X, y = Y, colour = yield, size = depth),
             alpha = 0.85) +
  geom_text(data = labels, aes(x = X, y = Y, label = species),
            fontface = "bold", size = 4) +
  facet_wrap(~TREAT, nrow = 1,
             labeller = as_labeller(c(Low  = "Low cutting frequency",
                                      High = "High cutting frequency"))) +
  scale_colour_gradientn(
    colours = c("#FBEFF1", "#EBA79F", "#E9B15E", "#E6D82B", "#B5D900", "#1FA32B"),
    limits = lims,
    name = expression("Predicted 3-year biomass yield (t ha"^{-1}*")")) +
  scale_size(range = c(0.8, 2.8)) +
  guides(size = "none") +
  coord_equal(clip = "off") +
  labs(title = "Predicted cumulative biomass yield (years 1-3) across four-species compositions",
       subtitle = paste0("Density: ", dens,
                         "  |  each point is one composition; corners are monocultures")) +
  theme_void() +
  theme(strip.text = element_text(face = "bold", margin = margin(b = 6)),
        legend.position = "bottom",
        legend.key.width = unit(2, "cm"),
        plot.title = element_text(face = "bold"))



###########