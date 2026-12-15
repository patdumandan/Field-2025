# FIGURE 2: A = TAXON OPTIMA; B/C = COMMUNITY CURVES
# Run after generating all *_overall_draws and *_temp_pred objects.
# A matrix row is one posterior curve; a column is one temperature.
# Your overall draws already contain p(move) * expected speed among movers.
# Taxa receive equal weights. Models were fitted separately, so posterior
# curves are sampled independently across taxa and sites.

library(ggplot2)
library(ggpubr)

# 1. COLLECT YOUR EXISTING OBJECTS ---------------------------------------

tpc_input <- function(draws, temp) list(draws = draws, temp = temp)

zac_predictions <- list(
  craneflies   = tpc_input(cran_overall_draws, cran_temp_pred),
  mosquitoes   = tpc_input(mos_overall_draws, mos_temp_pred),
  muscids      = tpc_input(mus_overall_draws, mus_temp_pred),
  empidids     = tpc_input(emp_overall_draws, emp_temp_pred),
  wolf_spiders = tpc_input(ws_overall_draws, ws_temp_pred)
)

kobb_predictions <- list(
  empidids     = tpc_input(empk_overall_draws, empk_temp_pred),
  muscids      = tpc_input(musk_overall_draws, musk_temp_pred),
  seed_bugs    = tpc_input(seedb_overall_draws, seedb_temp_pred),
  weevils      = tpc_input(weev_overall_draws, weev_temp_pred),
  wolf_spiders = tpc_input(wsk_overall_draws, wsk_temp_pred)
)

predictions <- list(Zackenberg = zac_predictions, Kobbefjord = kobb_predictions)
all_predictions <- c(zac_predictions, kobb_predictions)

# Basic checks: the number of matrix columns must match its temperature grid.
for (x in all_predictions) {
  if (!is.matrix(x$draws) || !is.numeric(x$draws) || nrow(x$draws) < 2 ||
      !is.numeric(x$temp) || length(x$temp) < 3 ||
      ncol(x$draws) != length(x$temp) || anyDuplicated(x$temp) ||
      any(!is.finite(x$temp)) || any(!is.finite(x$draws)) || any(x$draws < 0)) {
    stop("Each entry needs a nonnegative numeric draws matrix and a matching unique temperature grid.")
  }
}

# 2. CHOOSE TEMPERATURES THAT ALL TAXA/SITES COVER ------------------------
# Different taxa have different prediction grids. Use their overlapping
# range and align curves by linear interpolation, without extending ranges.

prediction_ranges <- data.frame(
  site = rep(names(predictions), lengths(predictions)),
  taxon = c(names(zac_predictions), names(kobb_predictions)),
  minimum = vapply(all_predictions, function(x) min(x$temp), numeric(1)),
  maximum = vapply(all_predictions, function(x) max(x$temp), numeric(1)),
  row.names = NULL
)

common_min <- max(prediction_ranges$minimum)
common_max <- min(prediction_ranges$maximum)
if (common_min >= common_max) stop("The prediction ranges have no common overlap.")

all_temperatures <- unlist(lapply(all_predictions, function(x) x$temp))
common_temp <- sort(unique(all_temperatures[
  all_temperatures >= common_min & all_temperatures <= common_max
]))
if (length(common_temp) < 3) stop("Too few temperatures in the overlapping prediction range.")
message("Comparing community curves from ", common_min, " to ", common_max, " °C.")

# 3. PREPARE EACH TAXON'S RELATIVE POSTERIOR CURVES -----------------------

set.seed(123)
n_draws <- min(2000L, vapply(all_predictions, function(x) nrow(x$draws), integer(1)))
relative <- list()
normalization_checks <- data.frame()

for (site in names(predictions)) {
  relative[[site]] <- list()
  
  for (taxon in names(predictions[[site]])) {
    x <- predictions[[site]][[taxon]]
    
    # Select the same number of complete posterior curves from each fit.
    ids <- sample.int(nrow(x$draws), n_draws)
    m <- x$draws[ids, , drop = FALSE]
    
    # Keep matrix columns aligned when sorting their actual temperatures.
    ord <- order(x$temp)
    original_temp <- x$temp[ord]
    m <- m[, ord, drop = FALSE]
    
    # Normalize EACH DRAW by its own maximum on its ORIGINAL grid.
    peaks <- apply(m, 1, max)
    if (any(peaks <= 0)) stop(site, " / ", taxon, ": a draw is zero everywhere.")
    normalization_checks <- rbind(normalization_checks, data.frame(
      site = site, taxon = taxon,
      fraction_peak_at_grid_edge = mean(m[, 1] == peaks | m[, ncol(m)] == peaks)
    ))
    m_relative <- sweep(m, 1, peaks, "/")
    
    # Evaluate the interpolated curves at identical temperatures.
    # Rows remain posterior draws; columns now correspond to common_temp.
    m_aligned <- t(vapply(seq_len(n_draws), function(i) {
      approx(x = original_temp, y = m_relative[i, ],
             xout = common_temp, method = "linear", rule = 1)$y
    }, numeric(length(common_temp))))
    if (any(!is.finite(m_aligned))) stop("Interpolation produced missing values.")
    
    relative[[site]][[taxon]] <- m_aligned
  }
}

if (any(normalization_checks$fraction_peak_at_grid_edge > 0)) {
  warning("Some taxon peaks reach their original prediction boundary. Inspect normalization_checks; normalization may depend on a truncated peak.")
}

# 4. AVERAGE TAXA TO CREATE THE COMMUNITY DRAWS ---------------------------
# Reduce(`+`, ...) adds the matrices element by element.
# Dividing by the number of taxa gives each taxon equal weight.
# Average FIRST, then summarize: do not average taxon medians or CI limits.

zac_all_draws <- Reduce(`+`, relative$Zackenberg) / length(relative$Zackenberg)
kobb_all_draws <- Reduce(`+`, relative$Kobbefjord) / length(relative$Kobbefjord)

shared_taxa <- intersect(names(zac_predictions), names(kobb_predictions))
if (!length(shared_taxa)) stop("No shared taxa were found.")

zac_shared_draws <- Reduce(`+`, relative$Zackenberg[shared_taxa]) / length(shared_taxa)
kobb_shared_draws <- Reduce(`+`, relative$Kobbefjord[shared_taxa]) / length(shared_taxa)

# Do not normalize these community draws again: differences in their peak
# heights indicate how synchronously taxa reach high relative performance.

# 5. SUMMARIZE THE COMMUNITY POSTERIOR AT EACH TEMPERATURE ----------------

summarise_community <- function(draw_matrix, site) {
  data.frame(
    site = site,
    temp = common_temp,
    median = apply(draw_matrix, 2, median),
    lower = apply(draw_matrix, 2, quantile, probs = .025),
    upper = apply(draw_matrix, 2, quantile, probs = .975)
  )
}

all_curves <- rbind(
  summarise_community(zac_all_draws, "Zackenberg"),
  summarise_community(kobb_all_draws, "Kobbefjord")
)
shared_curves <- rbind(
  summarise_community(zac_shared_draws, "Zackenberg"),
  summarise_community(kobb_shared_draws, "Kobbefjord")
)

# 6. ESTIMATE OVERALL Topt FOR EACH TAXON ON ITS ORIGINAL GRID ------------
# Calculate one optimum per posterior draw, then summarize those optima.
# This is NOT the optimum of the median curve or the speed-model parameter.

topt_summary <- data.frame()
topt_draws <- list()

for (site in names(predictions)) {
  topt_draws[[site]] <- list()
  for (taxon in names(predictions[[site]])) {
    x <- predictions[[site]][[taxon]]
    ord <- order(x$temp)
    temp <- x$temp[ord]
    m <- x$draws[, ord, drop = FALSE]
    peaks <- apply(m, 1, max)
    if (any(peaks <= 0)) stop(site, " / ", taxon, ": a draw is zero everywhere.")
    
    peak_indices <- apply(m, 1, which.max)
    optima <- temp[peak_indices]
    at_edge <- m[, 1] == peaks | m[, ncol(m)] == peaks
    optima[at_edge] <- NA_real_
    topt_draws[[site]][[taxon]] <- optima
    
    # If any draw is unresolved, label the estimate instead of silently
    # dropping those draws and reporting a conditional credible interval.
    q <- if (!any(at_edge)) {
      quantile(optima, c(.025, .5, .975), names = FALSE)
    } else {
      rep(NA_real_, 3)
    }
    topt_summary <- rbind(topt_summary, data.frame(
      site = site, taxon = taxon,
      lower = q[1], median = q[2], upper = q[3],
      n_draws = length(optima), n_boundary_draws = sum(at_edge)
    ))
  }
}

# Put shared taxa first (at the TOP), followed by site-exclusive taxa.
taxon_order <- c(sort(shared_taxa),
                 sort(setdiff(unique(topt_summary$taxon), shared_taxa)))
# Numeric row positions allow us to offset the two sites within each taxon.
topt_summary$y <- length(taxon_order) - match(topt_summary$taxon, taxon_order) + 1 +
  ifelse(topt_summary$site == "Zackenberg", .16, -.16)

# 7. PLOT PANELS A, B AND C ----------------------------------------------

site_colours <- c(Zackenberg = "#355C9A", Kobbefjord = "#C56A36")

plot_community <- function(curves, title, subtitle) {
  ggplot(curves, aes(temp, median, colour = site, fill = site)) +
    geom_ribbon(aes(ymin = lower, ymax = upper), alpha = .18, colour = NA) +
    geom_line(linewidth = .9) +
    scale_colour_manual(values = site_colours, name = "Site") +
    scale_fill_manual(values = site_colours, name = "Site") +
    coord_cartesian(ylim = c(0, 1.02)) +
    labs(title = title,subtitle=subtitle, x = "Temperature (°C)",
         y = "Mean relative performance") +
    theme_classic(base_size = 11) +
    theme(plot.title = element_text(face = "bold"))
}

p_A <- ggplot(topt_summary, aes(x = median, y = y, colour = site)) +
  geom_segment(aes(x = lower, xend = upper, yend = y), linewidth = .7, na.rm = TRUE) +
  geom_point(size = 2.7, na.rm = TRUE) +
  geom_text(data = topt_summary[is.na(topt_summary$median), ],
            aes(x = Inf), label = "Unresolved", hjust = 1.05,
            size = 3, show.legend = FALSE) +
  scale_colour_manual(values = site_colours, name = "Site") +
  scale_y_continuous(
    breaks = seq_along(taxon_order),
    labels = tools::toTitleCase(gsub("_", " ", rev(taxon_order))),
    limits = c(.5, length(taxon_order) + .5)
  ) +
  coord_cartesian(xlim = range(all_temperatures)) +
  labs(title = "Taxon-specific Topt",
       x = "Overall Topt (°C)", y = NULL) +
  theme_classic(base_size = 11) +
  theme(plot.title = element_text(face = "bold"), legend.position = "none")

p_B <- plot_community(all_curves, "Average community performance (relative)", subtitle="All sampled taxa")
p_C <- plot_community(shared_curves,"Average community performance (relative)", subtitle="Shared taxa only (n=3)")

# One optimum panel above the two community panels. The site colours match.
fig2=ggarrange(p_A, p_B, p_C, ncol=3)

# Optional inspection and saving:
# shared_taxa
# prediction_ranges
# normalization_checks
# topt_summary
# ggsave("Figure2_with_Topt.png", fig2, width = 11, height = 10,
#        units = "in", dpi = 600, bg = "white")

# Interpretation: these curves average relative expected locomotion across
# sampled taxa; they are not abundance-weighted or measures of absolute speed.
# The line is the posterior median of that taxon-average quantity.
# Ribbons are pointwise 95% credible intervals. The plotted domain is the
# overlap of PREDICTION ranges; it may still include experimental extrapolation.
# Interpolation approximates the original curves; a dense common model
# prediction grid is preferable when warm-side declines are very abrupt.

# Panel A points: posterior medians of taxon-specific overall optima.
# Panel A whiskers: 95% credible intervals for those optima.
# Panel A uses original grids, not the restricted common community grid.
# Grid spacing limits optimum resolution. Boundary draws are recorded in
# topt_summary; unresolved intervals do not imply an absence of site differences.
