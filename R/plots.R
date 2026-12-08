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
    figure_theme()
}

# Colours of the Weibull check: two Okabe-Ito colours that no health state uses
# in the other figures (state_colours), so neither reads as a state. The pair
# was checked to stay distinct under protanopia, deuteranopia and tritanopia,
# and the points and line also differ in shape. Sky blue is below 3:1 contrast
# on white, so the figure has a legend and its data are also written as a
# table, as for state_colours.
weibull_check_colours <- c(
  km = "#CC79A7",       # reddish purple
  weibull = "#56B4E9"   # sky blue
)

#' Plot the Weibull check
#'
#' Takes the Z-TRIAL control-arm Kaplan–Meier estimates from
#' `read_control_arm_km()` and a parameter set, and shows the estimates as
#' points with their 95% CIs, the Z-COHORT Weibull at the parameter set's
#' lambda and gamma as a line from 0 to 5 years, and the number at risk at each
#' time point. The estimates are drawn as points, not a step function, because
#' only these time points are reported.
plot_weibull_check <- function(km, params) {
  weibull_curve <- tibble::tibble(time = seq(0, 5, length.out = 201))
  weibull_curve$not_yet_progressed <- weibull_not_yet_progressed(params, weibull_curve$time)

  series_labels <- c(
    km = "Z-TRIAL control arm: Kaplan–Meier estimate with 95% CI",
    # To the precision of Z-COHORT Table 2, keeping trailing zeros
    weibull = paste0(
      "Z-COHORT Weibull (λ = ", formatC(params$progression_weibull_lambda, format = "f", digits = 3),
      ", γ = ", formatC(params$progression_weibull_gamma, format = "f", digits = 2), ")"
    )
  )

  # The numbers at risk sit in a row along the bottom of the panel, where no
  # curve reaches in the first 5 years
  at_risk_height <- 0.04

  ggplot2::ggplot() +
    ggplot2::geom_line(
      data = weibull_curve,
      ggplot2::aes(x = time, y = not_yet_progressed, colour = "weibull"),
      linewidth = 0.8, lineend = "round"
    ) +
    ggplot2::geom_errorbar(
      data = km[!is.na(km$lower_95), ],
      ggplot2::aes(x = years_from_randomisation, ymin = lower_95, ymax = upper_95, colour = "km"),
      width = 0.08, linewidth = 0.5, show.legend = FALSE
    ) +
    # A white ring keeps each point clear of the line where they overlap
    ggplot2::geom_point(
      data = km,
      ggplot2::aes(x = years_from_randomisation, y = not_yet_progressed),
      size = 3.4, colour = "white"
    ) +
    ggplot2::geom_point(
      data = km,
      ggplot2::aes(x = years_from_randomisation, y = not_yet_progressed, colour = "km"),
      size = 2.2
    ) +
    ggplot2::annotate(
      "text", x = km$years_from_randomisation, y = at_risk_height, label = km$number_at_risk,
      size = 3.2, colour = "#666666"
    ) +
    ggplot2::annotate(
      "text", x = 0, y = at_risk_height + 0.06, label = "Number at risk",
      hjust = 0, size = 3.2, colour = "#666666"
    ) +
    ggplot2::scale_x_continuous(
      name = "Years since diagnosis (years from randomisation in Z-TRIAL)",
      limits = c(0, 5),
      breaks = seq(0, 5, by = 0.5),
      expand = ggplot2::expansion(mult = 0.02)
    ) +
    ggplot2::scale_y_continuous(
      name = "Not yet progressed",
      limits = c(0, 1),
      breaks = seq(0, 1, by = 0.2),
      labels = scales::label_percent(),
      expand = ggplot2::expansion(mult = 0.01)
    ) +
    ggplot2::scale_colour_manual(
      values = weibull_check_colours,
      labels = series_labels,
      breaks = names(series_labels),
      name = NULL
    ) +
    # In the legend, the Kaplan–Meier estimate is a point and the Weibull a line
    ggplot2::guides(colour = ggplot2::guide_legend(
      override.aes = list(shape = c(16, NA), linetype = c(0, 1))
    )) +
    ggplot2::labs(
      title = "Progression on standard care: the Z-COHORT Weibull against Z-TRIAL",
      subtitle = "Deaths before progression are censored in both.",
      caption = "All data and sources are fictional."
    ) +
    figure_theme()
}

# The look shared by every figure
figure_theme <- function() {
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
