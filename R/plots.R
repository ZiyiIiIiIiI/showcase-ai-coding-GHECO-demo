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

# Colours of the PSA figures. Each shows a single series, the new-treatment
# strategy against the standard-care strategy, in Okabe-Ito blue, the colour of
# Sick on new treatment in the cohort trace (above 3:1 contrast on white).
# Reference lines and their labels are grey, and each is labelled directly, so
# none needs a legend.
psa_colour <- "#0072B2"
reference_colour <- "#666666"

# Pounds with thousands separators, as in -£12,500
label_pounds <- scales::label_currency(prefix = "£")

#' Plot the cost-effectiveness plane
#'
#' Takes the PSA runs from `run_psa()` and the cost-effectiveness thresholds,
#' and shows each run's incremental QALYs and costs (the new-treatment strategy
#' against the standard-care strategy), their mean, and a line through the
#' origin for each threshold. Runs below a line are cost-effective at that
#' threshold.
plot_cost_effectiveness_plane <- function(psa, thresholds) {
  means <- tibble::tibble(
    incremental_qalys = mean(psa$incremental_qalys),
    incremental_cost = mean(psa$incremental_cost)
  )

  # The plane always shows the origin, where the threshold lines start
  qaly_range <- range(c(0, psa$incremental_qalys))
  threshold_lines <- tibble::tibble(
    threshold = thresholds,
    x = qaly_range[1], xend = qaly_range[2],
    y = thresholds * qaly_range[1], yend = thresholds * qaly_range[2],
    label = paste0(label_pounds(thresholds), " per QALY")
  )

  ggplot2::ggplot(psa, ggplot2::aes(x = incremental_qalys, y = incremental_cost)) +
    ggplot2::geom_hline(yintercept = 0, colour = "#999999", linewidth = 0.4) +
    ggplot2::geom_vline(xintercept = 0, colour = "#999999", linewidth = 0.4) +
    ggplot2::geom_point(colour = psa_colour, alpha = 0.25, size = 0.9, stroke = 0) +
    ggplot2::geom_segment(
      data = threshold_lines,
      ggplot2::aes(x = x, xend = xend, y = y, yend = yend),
      colour = reference_colour, linewidth = 0.5, linetype = "dashed"
    ) +
    # Each label sits just past the end of its line, to the right of every run
    ggplot2::geom_text(
      data = threshold_lines,
      ggplot2::aes(x = xend, y = yend, label = label),
      hjust = -0.05, vjust = 0.5, size = 3.2, colour = reference_colour
    ) +
    # A white ring keeps the mean clear of the runs around it
    ggplot2::geom_point(data = means, size = 3.6, colour = "white") +
    ggplot2::geom_point(data = means, size = 2.4, colour = "#191919") +
    ggplot2::geom_text(
      data = means, label = "Mean",
      hjust = -0.3, vjust = 1.4, size = 3.2, colour = "#191919"
    ) +
    # Room on the right for the threshold labels
    ggplot2::scale_x_continuous(name = "Incremental QALYs", expand = ggplot2::expansion(mult = c(0.03, 0.2))) +
    ggplot2::scale_y_continuous(name = "Incremental costs", labels = label_pounds, expand = ggplot2::expansion(mult = 0.03)) +
    ggplot2::expand_limits(x = 0, y = 0) +
    ggplot2::labs(
      title = "Cost-effectiveness plane",
      subtitle = paste0(
        "New-treatment strategy against standard-care strategy: ", format(nrow(psa), big.mark = ","),
        " PSA runs. Costs and QALYs are discounted."
      ),
      caption = "Runs below a dashed line are cost-effective at that threshold. All data and sources are fictional."
    ) +
    figure_theme()
}

#' Plot the cost-effectiveness acceptability curve
#'
#' Takes the acceptability curve from `acceptability_curve()` and the
#' cost-effectiveness thresholds, and shows the probability that the
#' new-treatment strategy is cost-effective at each threshold, with a reference
#' line and its probability at each cost-effectiveness threshold. The
#' probability for the standard-care strategy is 1 minus this, and is in the
#' curve's table.
plot_acceptability_curve <- function(curve, thresholds) {
  at_thresholds <- curve[match(thresholds, curve$threshold), ]
  if (anyNA(at_thresholds$threshold)) {
    stop("The acceptability curve has no value at every cost-effectiveness threshold.")
  }
  at_thresholds$label <- paste0(
    scales::label_percent(accuracy = 0.1)(at_thresholds$new_treatment_strategy),
    " at ", label_pounds(at_thresholds$threshold)
  )

  ggplot2::ggplot(curve, ggplot2::aes(x = threshold, y = new_treatment_strategy)) +
    ggplot2::geom_vline(xintercept = thresholds, colour = reference_colour, linewidth = 0.5, linetype = "dashed") +
    ggplot2::geom_line(colour = psa_colour, linewidth = 0.8, lineend = "round", linejoin = "round") +
    ggplot2::geom_point(data = at_thresholds, size = 3.6, colour = "white") +
    ggplot2::geom_point(data = at_thresholds, size = 2.4, colour = psa_colour) +
    # Each label sits at the top of its reference line, to its right, clear of
    # the curve and of the other label
    ggplot2::geom_text(
      data = at_thresholds, ggplot2::aes(y = 1, label = label),
      hjust = -0.05, vjust = 1, size = 3.2, colour = reference_colour
    ) +
    ggplot2::scale_x_continuous(
      name = "Cost-effectiveness threshold (per QALY gained)",
      breaks = seq(0, 50000, by = 10000),
      labels = label_pounds,
      # Room on the right for the last tick label
      expand = ggplot2::expansion(mult = c(0.01, 0.03))
    ) +
    ggplot2::scale_y_continuous(
      name = "Probability the new-treatment strategy\nis cost-effective",
      limits = c(0, 1),
      breaks = seq(0, 1, by = 0.2),
      labels = scales::label_percent(),
      expand = ggplot2::expansion(mult = 0.01)
    ) +
    ggplot2::labs(
      title = "Cost-effectiveness acceptability curve",
      subtitle = "New-treatment strategy against standard-care strategy, from the PSA runs",
      caption = "All data and sources are fictional."
    ) +
    figure_theme()
}

#' Plot the convergence of the PSA
#'
#' Takes the PSA runs from `run_psa()` and the cost-effectiveness thresholds,
#' and shows the running mean of the incremental net monetary benefit at each
#' threshold over the runs, one panel per threshold, with a reference line at
#' its mean over all runs. A line that has settled on its reference line shows
#' that more runs would not change the mean.
plot_psa_convergence <- function(psa, thresholds) {
  panel_labels <- paste0("Incremental net monetary benefit at ", label_pounds(thresholds), " per QALY")
  running_means <- dplyr::bind_rows(lapply(seq_along(thresholds), function(i) {
    net_monetary_benefit <- psa[[net_monetary_benefit_column(thresholds[i])]]
    tibble::tibble(
      panel = panel_labels[i],
      run = psa$run,
      running_mean = cumsum(net_monetary_benefit) / seq_along(net_monetary_benefit)
    )
  }))
  running_means$panel <- factor(running_means$panel, levels = panel_labels)

  final_means <- running_means[running_means$run == max(running_means$run), ]
  final_means$label <- paste0("Mean of all runs: ", label_pounds(round(final_means$running_mean)))

  ggplot2::ggplot(running_means, ggplot2::aes(x = run, y = running_mean)) +
    ggplot2::geom_hline(
      data = final_means, ggplot2::aes(yintercept = running_mean),
      colour = reference_colour, linewidth = 0.5, linetype = "dashed"
    ) +
    ggplot2::geom_line(colour = psa_colour, linewidth = 0.6, lineend = "round", linejoin = "round") +
    ggplot2::geom_text(
      data = final_means, ggplot2::aes(label = label),
      hjust = 1, vjust = -0.8, size = 3.2, colour = reference_colour
    ) +
    ggplot2::facet_wrap(ggplot2::vars(panel), ncol = 1, scales = "free_y") +
    ggplot2::scale_x_continuous(
      name = "Number of PSA runs",
      labels = scales::label_comma(),
      # Room on the right for the last tick label
      expand = ggplot2::expansion(mult = c(0.01, 0.03))
    ) +
    ggplot2::scale_y_continuous(name = "Running mean", labels = label_pounds) +
    ggplot2::labs(
      title = "Convergence of the PSA",
      subtitle = "Running mean over the PSA runs, new-treatment strategy against standard-care strategy",
      caption = "Each panel has its own vertical scale. All data and sources are fictional."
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
