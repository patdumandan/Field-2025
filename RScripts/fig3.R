# FIGURE 3: shared-taxon curves and site differences in overall Topt.
# Standalone functions; use your existing zac_predictions/kobb_predictions.
# Each named taxon entry: list(draws = overall_draws, temp = temp_pred).
# Uses each taxon's ORIGINAL grid; no interpolation or common-range cutoff.
# Assumes the taxon/site fits are independent, as in your current workflow.

library(ggplot2)
library(dplyr)
library(ggpubr)

shared_curve_metrics <- function(y, temp) {
  peak <- max(y)
  if (peak <= 0) stop("Cannot derive relative traits from a curve that is zero everywhere.")
  peak_index <- which.max(y)
  peak_at_edge <- y[1] == peak || y[length(y)] == peak
  c(Topt = if (peak_at_edge) NA_real_ else temp[peak_index],
    peak_at_edge = as.numeric(peak_at_edge))
}

shared_trait_summary <- function(x) {
  # Do not discard unresolved draws and silently condition on the remainder.
  # A complete-posterior summary is shown only when all draws are resolved.
  valid <- is.finite(x)
  q <- if (all(valid)) quantile(x, c(.025, .5, .975), names = FALSE) else rep(NA_real_, 3)
  data.frame(lower = q[1], median = q[2], upper = q[3],
             n_total = length(x), n_valid = sum(valid),
             fraction_resolved = mean(valid),
             probability_positive = if (all(valid)) mean(x > 0) else NA_real_)
}

make_shared_taxa_figure <- function(zackenberg, kobbefjord, seed = 123) {
  sites <- c("Zackenberg", "Kobbefjord")
  inputs <- list(Zackenberg = zackenberg, Kobbefjord = kobbefjord)
  for (site in sites) {
    x <- inputs[[site]]
    if (!is.list(x) || !length(x) || is.null(names(x)) ||
        anyNA(names(x)) || any(!nzchar(names(x))) || anyDuplicated(names(x))) {
      stop(site, ": supply a nonempty list with unique taxon names.")
    }
  }
  shared <- sort(intersect(names(zackenberg), names(kobbefjord)))
  if (!length(shared)) stop("No shared taxon names were found.")
  
  curve_records <- metric_records <- range_records <- list()
  for (taxon in shared) {
    for (site in sites) {
      x <- inputs[[site]][[taxon]]
      if (!is.list(x) || !all(c("draws", "temp") %in% names(x))) {
        stop(site, " / ", taxon, ": entry must contain draws and temp.")
      }
      m <- x$draws
      temp <- x$temp
      if (!is.matrix(m) || !is.numeric(m) || nrow(m) < 2 ||
          !is.numeric(temp) || length(temp) < 3 || ncol(m) != length(temp) ||
          any(!is.finite(m)) || any(m < 0) || any(!is.finite(temp)) || anyDuplicated(temp)) {
        stop(site, " / ", taxon, ": invalid matrix or temperature grid.")
      }
      ord <- order(temp)
      temp <- temp[ord]
      m <- m[, ord, drop = FALSE]
      peaks <- apply(m, 1, max)
      if (any(peaks <= 0)) stop(site, " / ", taxon, ": zero performance everywhere in a draw.")
      key <- paste(site, taxon, sep = ":")
      
      # LEFT COLUMN: normalize each draw, then summarize at each temperature.
      relative <- sweep(m, 1, peaks, "/")
      q <- apply(relative, 2, quantile, probs = c(.025, .5, .975), names = FALSE)
      curve_records[[key]] <- data.frame(
        site = site, taxon = taxon, temp = temp,
        lower = q[1, ], median = q[2, ], upper = q[3, ]
      )
      
      # RIGHT COLUMN: extract the optimum from every original draw.
      metrics <- as.data.frame(t(apply(m, 1, shared_curve_metrics, temp = temp)))
      metric_records[[key]] <- cbind(
        data.frame(site = site, taxon = taxon, .draw = seq_len(nrow(m))), metrics
      )
      range_records[[key]] <- data.frame(
        site = site, taxon = taxon, minimum = min(temp), maximum = max(temp),
        fraction_peak_at_edge = mean(metrics$peak_at_edge)
      )
    }
  }
  curve_summary <- bind_rows(curve_records)
  trait_draws <- bind_rows(metric_records)
  prediction_ranges <- bind_rows(range_records)
  
  # Pair independent posterior metric draws between sites, not individuals.
  set.seed(seed)
  contrast_records <- summary_records <- list()
  for (taxon in shared) {
    z <- metric_records[[paste("Zackenberg", taxon, sep = ":")]]
    k <- metric_records[[paste("Kobbefjord", taxon, sep = ":")]]
    n <- min(nrow(z), nrow(k))
    z_ids <- sample.int(nrow(z), n)
    k_ids <- sample.int(nrow(k), n)
    d <- data.frame(taxon = taxon, .draw = seq_len(n),
                    Topt = z$Topt[z_ids] - k$Topt[k_ids])
    contrast_records[[taxon]] <- d
    stats <- shared_trait_summary(d$Topt)
    # Require complete original site posteriors, not just a selected subset.
    stats$source_posteriors_complete <- all(is.finite(z$Topt)) && all(is.finite(k$Topt))
    if (!stats$source_posteriors_complete) {
      stats[c("lower", "median", "upper", "probability_positive")] <- NA_real_
    }
    stats$zackenberg_boundary_fraction <- mean(!is.finite(z$Topt))
    stats$kobbefjord_boundary_fraction <- mean(!is.finite(k$Topt))
    summary_records[[taxon]] <- cbind(data.frame(taxon = taxon, metric = "Topt"), stats)
  }
  contrast_draws <- bind_rows(contrast_records)
  contrast_summary <- bind_rows(summary_records)
  
  # Fixed temperature axis across rows, but retain each curve's own domain.
  temperature_limits <- range(c(prediction_ranges$minimum, prediction_ranges$maximum))
  colours <- c(Zackenberg = "#355C9A", Kobbefjord = "#C56A36")
  contrast_limit <- function(metric) {
    s <- contrast_summary[contrast_summary$metric == metric, ]
    values <- c(s$lower, s$upper)
    values <- values[is.finite(values)]
    extent <- if (length(values)) max(abs(values)) * 1.15 else diff(temperature_limits)
    if (extent == 0) extent <- 1
    c(-extent, extent)
  }
  optimum_limits <- contrast_limit("Topt")
  
  contrast_panel <- function(taxon_name, metric_name, limits, title, x_label) {
    s <- contrast_summary[contrast_summary$taxon == taxon_name &
                            contrast_summary$metric == metric_name, ]
    p <- ggplot(s, aes(x = median, y = .5)) +
      geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
      geom_segment(aes(x = lower, xend = upper, yend = .5), linewidth = .8, na.rm = TRUE) +
      geom_point(size = 2.7, na.rm = TRUE) +
      coord_cartesian(xlim = limits, ylim = c(0, 1)) +
      scale_y_continuous(breaks = NULL) +
      labs(title = title, x = x_label, y = NULL) +
      theme_classic(base_size = 11) +
      theme(axis.line.y = element_blank(), plot.title = element_text(face = "bold", size = 11))
    if (!is.finite(s$median)) {
      p <- p + annotate("text", x = 0, y = .5, label = "Unresolved\n(prediction boundary)", size = 3)
    }
    p
  }
  
  plots <- list()
  for (i in seq_along(shared)) {
    taxon <- shared[i]
    curves <- curve_summary[curve_summary$taxon == taxon, ]
    taxon_label <- tools::toTitleCase(gsub("_", " ", taxon))
    p_curve <- ggplot(curves, aes(temp, median, colour = site, fill = site)) +
      geom_ribbon(aes(ymin = lower, ymax = upper), alpha = .18, colour = NA) +
      geom_line(linewidth = .85) +
      scale_colour_manual(values = colours, name = "Site") +
      scale_fill_manual(values = colours, name = "Site") +
      coord_cartesian(xlim = temperature_limits, ylim = c(0, 1.02)) +
      labs(title = taxon_label, x = "Temperature (°C)", y = "Rel. performance") +
      theme_classic(base_size = 11) +
      theme(plot.title = element_text(face = "bold"))
    p_opt <- contrast_panel(taxon, "Topt", optimum_limits,
                            if (i == 1) "Optimum difference" else " ",
                            "Zackenberg − Kobbefjord (°C)")
    plots <- c(plots, list(p_curve, p_opt))
  }
  panel_labels <- c("A", "B", rep("", max(0, length(plots) - 2)))
  figure <- ggarrange(plotlist = plots, ncol = 2, nrow = length(shared),
                      widths = c(1.65, 1), labels = panel_labels,
                      common.legend = TRUE, legend = "bottom", align = "hv")
  if (any(!contrast_summary$source_posteriors_complete)) {
    warning("Some contrasts are unresolved because original curves reach prediction boundaries. Inspect contrast_summary; missing intervals are not evidence of no site difference.")
  }
  list(figure = figure, shared_taxa = shared, curve_summary = curve_summary,
       trait_draws = trait_draws, contrast_draws = contrast_draws,
       contrast_summary = contrast_summary, prediction_ranges = prediction_ranges)
}

# RUN -----------------------------------------------------------------
# source("figure3_shared_taxa.R")
# fig3 <- make_shared_taxa_figure(zac_predictions, kobb_predictions)
# print(fig3$figure)
# fig3$contrast_summary
# fig3$prediction_ranges
# ggsave("Figure3_shared_taxa.png", fig3$figure,
#        width = 11, height = 9, units = "in", dpi = 600, bg = "white")
# write.csv(fig3$contrast_summary, "Figure3_contrasts.csv", row.names = FALSE)
#
# Points and whiskers: posterior medians and 95% credible intervals of
# site DIFFERENCES, not the separate site estimates. Positive means higher
# overall Topt in Zackenberg.
# Estimates use original prediction grids. Grid spacing limits precision.
# Predictions outside experimental temperatures remain extrapolations.
# Taxon curves are normalized draw by draw; absolute speeds are not compared.
# Unresolved draws are not silently excluded from posterior summaries.

fig3=make_shared_taxa_figure(
  zackenberg = zac_predictions,
  kobbefjord = kobb_predictions,
  seed = 123)

