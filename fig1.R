# Figure 1: sampled taxonomic composition and taxon-specific TPCs.
# Requires existing ggplot objects for Zackenberg and Kobbefjord.
# Packages: ggplot2, ggpubr. No models are refitted.
# See the example at the bottom; replace the two plot object names.

library(ggplot2)
library(ggpubr)

make_figure1 <- function(
    zackenberg_plot,
    kobbefjord_plot,
    zackenberg_taxa = c(
      "craneflies", "empidids", "mosquitoes", "muscids", "wolf_spiders"
    ),
    kobbefjord_taxa = c(
      "empidids", "muscids", "seed_bugs", "weevils", "wolf_spiders"
    ),
    tested_ranges = NULL
) {
  # The default taxon lists reproduce the supplied figure. Edit them if needed.
  # Optional tested_ranges: named list of actual experimental ranges, e.g.
  # list(Zackenberg = c(min_temperature, max_temperature),
  #      Kobbefjord = c(min_temperature, max_temperature)).
  # Dashed lines mark these limits; curves beyond them are extrapolations.
  stopifnot(
    inherits(zackenberg_plot, "ggplot"),
    inherits(kobbefjord_plot, "ggplot"),
    length(zackenberg_taxa) > 0L,
    length(kobbefjord_taxa) > 0L,
    !anyNA(zackenberg_taxa),
    !anyNA(kobbefjord_taxa)
  )
  
  taxon_order <- sort(unique(c(zackenberg_taxa, kobbefjord_taxa)))
  membership <- expand.grid(
    site = c("Zackenberg", "Kobbefjord"),
    taxon = taxon_order,
    stringsAsFactors = FALSE
  )
  membership$represented <- ifelse(
    membership$site == "Zackenberg",
    membership$taxon %in% zackenberg_taxa,
    membership$taxon %in% kobbefjord_taxa
  )
  membership$status <- factor(
    ifelse(membership$represented, "Represented", "Not represented"),
    levels = c("Represented", "Not represented")
  )
  membership$site <- factor(
    membership$site, levels = c("Kobbefjord", "Zackenberg")
  )
  membership$taxon <- factor(membership$taxon, levels = taxon_order)
  
  p_membership <- ggplot(membership, aes(taxon, site)) +
    geom_point(aes(fill = status), shape = 21, size = 5,
               colour = "grey35", stroke = 0.6) +
    scale_fill_manual(
      values = c("Represented" = "#243B53", "Not represented" = "white"),
      drop = FALSE
    ) +
    scale_x_discrete(labels = function(x) tools::toTitleCase(gsub("_", " ", x))) +
    scale_y_discrete(labels = c(
      Kobbefjord = "Kobbefjord (Low Arctic)",
      Zackenberg = "Zackenberg (High Arctic)"
    )) +
    labs(x = NULL, y = NULL, fill = NULL,
         title = "Taxa represented in the locomotion dataset") +
    theme_classic(base_size = 11) +
    theme(
      axis.line = element_blank(),
      axis.ticks = element_blank(),
      axis.text.x = element_text(angle = 30, hjust = 1),
      legend.position = "bottom",
      plot.title = element_text(face = "bold", size = 12),
      plot.margin = margin(8, 15, 5, 15)
    )
  
  curve_theme <- theme(
    plot.title = element_text(face = "bold", size = 12),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10),
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9),
    legend.position = "bottom",
    plot.margin = margin(8, 8, 5, 8)
  )
  
  p_zac <- zackenberg_plot +
    labs(title = "Zackenberg (High Arctic)", x = "Temperature (°C)",
         y = "Relative overall locomotor performance") + curve_theme
  p_kob <- kobbefjord_plot +
    labs(title = "Kobbefjord (Low Arctic)", x = "Temperature (°C)",
         y = "Relative overall locomotor performance") + curve_theme
  
  if (!is.null(tested_ranges)) {
    for (site in c("Zackenberg", "Kobbefjord")) {
      bounds <- tested_ranges[[site]]
      if (!is.numeric(bounds) || length(bounds) != 2L ||
          any(!is.finite(bounds)) || bounds[1] >= bounds[2]) {
        stop("tested_ranges must contain two increasing finite values per site.")
      }
      boundary_layer <- geom_vline(
        xintercept = bounds, linetype = "dashed",
        colour = "grey40", linewidth = 0.4, show.legend = FALSE
      )
      if (site == "Zackenberg") p_zac <- p_zac + boundary_layer
      if (site == "Kobbefjord") p_kob <- p_kob + boundary_layer
    }
  }
  
  # Keep separate legends: the two sites contain different taxon sets.
  curve_row <- ggarrange(
    p_zac, p_kob, ncol = 2, nrow = 1,
    labels = c("B", "C"), font.label = list(size = 14, face = "bold"),
    align = "hv"
  )
  figure <- ggarrange(
    p_membership, curve_row, ncol = 1, nrow = 2,
    heights = c(1.15, 3), labels = c("A", ""),
    font.label = list(size = 14, face = "bold")
  )
  
  list(figure = figure, membership = membership,
       panels = list(A = p_membership, B = p_zac, C = p_kob))
}

# EXAMPLE: replace zac_plot and kob_plot with your existing ggplot object names.
# Run this after the code that creates those plots.
# fig1 <- make_figure1(zackenberg_plot = zac_plot,
#                      kobbefjord_plot = kob_plot)
# print(fig1$figure)
# ggsave("Figure1_TPCs.png", fig1$figure,
#        width = 12, height = 8.5, units = "in", dpi = 600, bg = "white")
# ggsave("Figure1_TPCs.pdf", fig1$figure,
#        width = 12, height = 8.5, units = "in", bg = "white")

# Existing curve colours, posterior lines, normalization, and axis limits
# are preserved. Ensure the input plots use matching colours and axis limits.
# If either input was created with a fixed theme legend position, it is
# changed to bottom here. No artificial posterior data are generated.

fig1 <- make_figure1(
  zackenberg_plot = zac_comm,
  kobbefjord_plot = kobb_comm
)

print(fig1$figure)
