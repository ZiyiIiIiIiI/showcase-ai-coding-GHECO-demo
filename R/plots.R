# Figures. These are checked by rendering and looking at them, not by unit tests.

state_labels <- c(
  sick_on_new_treatment = "Sick on new treatment",
  sick_off_new_treatment = "Sick off new treatment",
  sicker = "Sicker",
  dead = "Dead"
)

strategy_labels <- c(
  new_treatment = "New-treatment strategy",
  standard_care = "Standard-care strategy"
)

# One colour per health state, the same in every figure: four colours from the
# Okabe-Ito palette, cool for the Sick states and warm for Sicker and Dead.
# The lines cross, so every pair (not just neighbours) was checked to stay
# distinct under protanopia, deuteranopia and tritanopia. Orange is below 3:1
# contrast on white, so every figure that uses these colours has a legend and its
# data are also written as a table.
state_colours <- c(
  sick_on_new_treatment = "#0072B2",   # blue
  sick_off_new_treatment = "#009E73",  # bluish green
  sicker = "#D55E00",                  # vermillion
  dead = "#E69F00"                     # orange
)

#' Plot the cohort trace
#'
#' Takes the `trace` returned by `run_model()` and shows the proportion of the
#' cohort in each health state over time, one panel per strategy.
plot_cohort_trace <- function(trace) {
  start_age <- min(trace$age)
  end_age <- max(trace$age)

  long_trace <- tidyr::pivot_longer(
    trace,
    cols = dplyr::all_of(names(state_labels)),
    names_to = "state",
    values_to = "proportion"
  )
  long_trace$state <- factor(state_labels[long_trace$state], levels = state_labels)
  long_trace$strategy <- factor(
    strategy_labels[long_trace$strategy],
    levels = strategy_labels[names(strategy_labels) %in% trace$strategy]
  )

  ggplot2::ggplot(long_trace, ggplot2::aes(x = time_since_diagnosis, y = proportion, colour = state)) +
    ggplot2::geom_line(linewidth = 0.8, lineend = "round", linejoin = "round") +
    ggplot2::facet_wrap(ggplot2::vars(strategy)) +
    ggplot2::scale_x_continuous(
      name = "Years since diagnosis",
      breaks = seq(0, 50, by = 5),
      expand = ggplot2::expansion(mult = 0.01)
    ) +
    ggplot2::scale_y_continuous(
      name = "Proportion of cohort",
      limits = c(0, 1),
      breaks = seq(0, 1, by = 0.2),
      labels = scales::label_percent(),
      expand = ggplot2::expansion(mult = 0.01)
    ) +
    ggplot2::scale_colour_manual(
      values = stats::setNames(state_colours, state_labels[names(state_colours)]),
      name = NULL,
      drop = FALSE
    ) +
    ggplot2::labs(
      title = "Cohort trace",
      subtitle = paste0("Monthly cycles from diagnosis at age ", round(start_age), " to age ", round(end_age)),
      caption = "All data and sources are fictional."
    ) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = "#191919"),
      axis.text = ggplot2::element_text(colour = "#666666"),
      plot.subtitle = ggplot2::element_text(colour = "#666666"),
      plot.caption = ggplot2::element_text(colour = "#666666"),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "#e6e6e6", linewidth = 0.3),
      strip.text = ggplot2::element_text(face = "bold", hjust = 0),
      legend.position = "top",
      legend.justification = "left",
      plot.background = ggplot2::element_rect(fill = "white", colour = NA)
    )
}
