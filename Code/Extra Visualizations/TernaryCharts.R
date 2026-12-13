install.packages("cowplot")
library(cowplot)

data(sim4) # <-- this is my experiment data

mod <- glm(response ~ 0 + (p1 + p2 + p3 + p4 + p5 + p6)^2, data = sim4) # <-- this is my model

head(conditional_ternary_data(prop = c("p1", "p2", "p3", "p4", "p5", "p6"),
                              tern_vars = c("p1", "p2", "p3"),
                              conditional = data.frame("p4" = c(0, 0.2, 0.5)),
                              add_var = list("YEARN" = c(1, 2, 3),
                                             "TREAT" = c("Low","High"),
                                             "DENS" = c("High", "Low")),
                              model = mod,
                              resolution = 1)) # this predicts using the model

prep_conditional_ternary_data <- conditional_ternary_data(prop = c("G1", "G2", "L1", "L2"),
                              tern_vars = c("G2", "L1", "L2"),
                              conditional = data.frame("G1" = 0.5),
                              add_var = list("YEARN" = c("1", "2", "3"),
                                             "TREAT" = c("Low","High"),
                                             "DENS" = c("High", "Low")),
                              model = m.DI.UN,
                              resolution = 1)

#View(prep_conditional_ternary_data)
prep_conditional_ternary_data <- prep_conditional_ternary_data %>%
  filter(DENS == "High") %>%
  group_by(.x, .y, TREAT) %>%
  mutate(total = sum(.Pred)) %>%
  ungroup()

prep_conditional_ternary_data_simple <- prep_conditional_ternary_data %>%
  filter(YEARN == 1)

conditional_ternary_plot(data = prep_conditional_ternary_data_simple,
                         col_var = "total",
                         vertex_label_size = 7,
                         axis_label_size = 6,
                         nlevels = 15) +
  facet_wrap(~TREAT) +
  labs(
    title = "Predicted 3-year Biomass Yield by Species Composition & Relative Abundance",
    subtitle = "G1 held constant at 0.5 (50% of sown mixture)",
    #alt = paste("Treatment: ", "TREAT"),
    fill = expression(bold("Predicted Biomass Yield (t ha"^-1*")")))  +
  theme(
    title = element_text(angle = 0, color='black', face='bold', size = 10),
    plot.subtitle = element_text(size = 12, face = 'bold', margin = margin(b = 5, t = 5)),
    #strip.text = element_blank(),
    legend.title = element_text(face='bold', size = 10)
  )

# TREAT = HIGH

prep_conditional_ternary_data_simple.high <- prep_conditional_ternary_data %>%
  filter(YEARN == 1, TREAT == "High")

plot_ternary_high <- conditional_ternary_plot(data = prep_conditional_ternary_data_simple.high,
                         col_var = "total",
                         vertex_label_size = 7,
                         axis_label_size = 6,
                         nlevels = 20,
                         lower_lim = 0,
                         upper_lim = 21,
                         ncol = 2) +
  labs(
    title = "Treatmeant: High Cutting Frequency",
    subtitle = NULL
    #fill = expression(bold("Predicted Biomass Yield (t ha"^-1*")"))
  )  +
  theme(
    title = element_text(angle = 0, color='black', face='bold', size = 10),
    plot.subtitle = element_text(size = 12, face = 'bold', margin = margin(b = 5, t = 5)),
    #strip.text = element_blank(),
    legend.title = element_text(face='bold', size = 10)
  )

# TREAT = LOW

prep_conditional_ternary_data_simple.low <- prep_conditional_ternary_data %>%
  filter(YEARN == 1, TREAT == "Low")

plot_ternary_low <- conditional_ternary_plot(data = prep_conditional_ternary_data_simple.low,
                         col_var = "total",
                         vertex_label_size = 7,
                         axis_label_size = 6,
                         nlevels = 20,
                         lower_lim = 0,
                         upper_lim = 21,
                         ncol = 2) +
  labs(
    title = "Treatmeant: Low Cutting Frequency",
    subtitle = NULL
    #fill = expression(bold("Predicted Biomass Yield (t ha"^-1*")"))
    )  +
  theme(
    title = element_text(angle = 0, color='black', face='bold', size = 11),
    strip.text = element_blank(),
    plot.subtitle = element_text(size = 10, face = 'bold', margin = margin(b = 5, t = 5)),
    legend.position = "none")
  )