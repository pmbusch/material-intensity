## S15 - EndUseShares8.R (supporting figure S15)
## World end-use shares of material flows, 1970-2016, by the 8 sub-end-uses
## (S14 shows the same at 4 end uses). Metal ores have no roads share and
## non-metallic minerals no durables share, so each panel shows 7 bands. Stops
## at 2016 as S14 does: MISO end-use data ends there and later shares are flat.
##
## Input:   Parameters/Intermediate/UNEP_flows_subenduse.csv
## Outputs: Figures/Supporting-Figures/S15_EndUseShares8_World.png (+ SVG)
##          Figures/Supporting-Figures/RawData/S15_EndUseShares8_World.csv

source("Scripts/00-Libraries.R", encoding = "UTF-8")
pb_set_geom_defaults("largeFont")

SUB_USE_LABELS <- c(
  "residential" = "Residential Bldg",
  "non_residential" = "Non-residential Bldg",
  "roads" = "Roads",
  "civil_engineering" = "Civil eng.",
  "machinery_group" = "Machinery",
  "vehicles_group" = "Vehicles",
  "durables" = "Durables",
  "packaging" = "Packaging"
)
LABEL_YEAR <- 1984 # before the 1995 jump in the metal civil share
LABEL_MIN_SHARE <- 0.03 # bands below this share stay unlabelled
DARK_BANDS <- c("Residential Bldg", "Roads", "Machinery", "Durables")


# Data --------------------------------------------------------------------

shares <- read_csv("Parameters/Intermediate/UNEP_flows_subenduse.csv", show_col_types = FALSE) %>%
  filter(year <= 2016) %>%
  mutate(end_use = factor(SUB_USE_LABELS[sub_use], levels = unname(SUB_USE_LABELS))) %>%
  group_by(material, year, end_use) %>%
  summarise(flow_Mt = sum(flow_Mt, na.rm = TRUE), .groups = "drop") %>%
  group_by(material, year) %>%
  mutate(share = flow_Mt / sum(flow_Mt)) %>%
  ungroup() %>%
  filter(share > 0)

# Band midpoints at the label year (first factor level stacks on top)
band_labels <- shares %>%
  filter(year == LABEL_YEAR) %>%
  arrange(material, desc(end_use)) %>%
  group_by(material) %>%
  mutate(midpoint = cumsum(share) - share / 2) %>%
  ungroup() %>%
  filter(share >= LABEL_MIN_SHARE)


# Figure ------------------------------------------------------------------

# One plot per material, side by side: each panel keeps its own y axis title and labels
p_s02 <- list()
for (m in unique(shares$material)) {
  p_s02[[m]] <- ggplot(shares |> filter(material == m), aes(x = year, y = share, fill = end_use)) +
    geom_area(colour = "black", linewidth = 0.1) +
    geom_text(
      data = band_labels |> filter(material == m),
      aes(x = LABEL_YEAR, y = midpoint, label = end_use, colour = end_use %in% DARK_BANDS),
      inherit.aes = FALSE, fontface = "bold", show.legend = FALSE
    ) +
    facet_wrap(~material) +
    scale_fill_manual(values = PALETTE_SUBENDUSE, guide = "none") +
    scale_colour_manual(values = c("TRUE" = "white", "FALSE" = "black"), guide = "none") +
    scale_x_continuous(breaks = seq(1970, 2010, by = 10)) +
    scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
    coord_cartesian(expand = FALSE, clip = "off") +
    labs(x = NULL, y = "Share of total flow") +
    theme_pb_large() +
    theme(plot.margin = margin(t = 4, r = 10, b = 4, l = 4, unit = "pt"))
}
patchwork::wrap_plots(p_s02, nrow = 1)

dir.create("Figures/Supporting-Figures/RawData", showWarnings = FALSE, recursive = TRUE)
dir.create("Figures/SVG/Supporting-Figures", showWarnings = FALSE, recursive = TRUE)
ggsave("Figures/Supporting-Figures/S15_EndUseShares8_World.png", ggplot2::last_plot(), units = "cm", dpi = 600, width = 17.4, height = 8.7)
ggsave("Figures/SVG/Supporting-Figures/S15_EndUseShares8_World.svg", ggplot2::last_plot(), units = "cm", width = 17.4, height = 8.7)
clean_svg("Figures/SVG/Supporting-Figures/S15_EndUseShares8_World.svg")
write_csv(shares, "Figures/Supporting-Figures/RawData/S15_EndUseShares8_World.csv")

# EoF
