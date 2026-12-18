# Forest area (% of land area): clean the World Bank ESG data and build three figures.
# Data: World Bank ESG, series AG.LND.FRST.ZS (FAO).
# Run in RStudio: open this script and click Source.
# Run in a terminal: Rscript forest_area_analysis.R

# ---- Packages ----
pkgs <- c("readr", "dplyr", "tidyr", "stringr", "ggplot2", "scales",
          "ggrepel", "sf", "rnaturalearth", "rnaturalearthdata",
          "plotly", "htmlwidgets")
to_install <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(to_install)) install.packages(to_install, repos = "https://cloud.r-project.org")
invisible(lapply(pkgs, library, character.only = TRUE))

# ---- Relative paths ----
# Resolve the script's own folder so data/ and outputs/ work under Source or Rscript.
get_script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  f <- grep("^--file=", args, value = TRUE)
  if (length(f)) return(dirname(normalizePath(sub("^--file=", "", f))))
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    p <- rstudioapi::getSourceEditorContext()$path
    if (nzchar(p)) return(dirname(normalizePath(p)))
  }
  getwd()
}
setwd(get_script_dir())

dir.create("data/processed",        showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/figures",       showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/interactive",   showWarnings = FALSE, recursive = TRUE)

# ---- pandoc discovery ----
# saveWidget(selfcontained = TRUE) needs pandoc. RStudio provides it; under plain
# Rscript, point R at a bundled copy so the script runs top-to-bottom either way.
if (!nzchar(Sys.which("pandoc")) && !nzchar(Sys.getenv("RSTUDIO_PANDOC"))) {
  exe  <- if (.Platform$OS.type == "windows") "pandoc.exe" else "pandoc"
  dirs <- Sys.glob(c(
    file.path(Sys.getenv("ProgramFiles"),       "RStudio", "resources", "app", "bin", "quarto", "bin", "tools"),
    file.path(Sys.getenv("ProgramFiles(x86)"),  "RStudio", "resources", "app", "bin", "quarto", "bin", "tools"),
    file.path(Sys.getenv("ProgramFiles"),       "RStudio", "bin", "quarto", "bin", "tools"),
    file.path(Sys.getenv("ProgramFiles"),       "RStudio", "bin", "pandoc"),
    file.path(Sys.getenv("LOCALAPPDATA"),        "Pandoc"),
    "/usr/lib/rstudio/resources/app/bin/quarto/bin/tools",
    "/usr/lib/rstudio-server/bin/quarto/bin/tools",
    "/Applications/RStudio.app/Contents/Resources/app/bin/quarto/bin/tools",
    "/opt/quarto/bin/tools"))
  hit <- dirs[file.exists(file.path(dirs, exe))]
  if (length(hit)) Sys.setenv(RSTUDIO_PANDOC = hit[1])
}

# ---- Read and clean ----
raw_path <- "data/raw/forest_area_raw.csv"

# The extract mixes World Bank aggregates (regions, income and lending groups) in
# with real countries; flag them by code so each figure can use the right rows.
agg_codes <- c("ARB","CSS","CEB","EAR","EAS","EAP","TEA","EMU","ECS","ECA","TEC",
               "EUU","FCS","HPC","HIC","IBD","IBT","IDB","IDX","IDA","LTE","LCN",
               "LAC","TLA","LDC","LMY","LIC","LMC","MEA","MNA","TMN","MIC","NAC",
               "OED","OSS","PSS","PST","PRE","SST","SAS","TSA","SSF","SSA","TSS",
               "UMC","WLD")

# ".." is the DataBank missing-value marker, so read it as NA; footer rows have no
# country code and drop out at the filter below.
raw <- readr::read_csv(raw_path, na = c("..", ""), show_col_types = FALSE)

clean <- raw %>%
  filter(`Series Code` == "AG.LND.FRST.ZS", !is.na(`Country Code`)) %>%
  select(country_name = `Country Name`,
         country_code = `Country Code`,
         matches("^\\d{4} \\[YR\\d{4}\\]$")) %>%
  pivot_longer(cols = -c(country_name, country_code),
               names_to = "year", values_to = "forest_pct") %>%
  mutate(year       = as.integer(str_sub(year, 1, 4)),
         forest_pct = as.numeric(forest_pct)) %>%
  filter(!is.na(forest_pct)) %>%
  mutate(type = if_else(country_code %in% agg_codes, "aggregate", "country")) %>%
  arrange(type, country_name, year)

readr::write_csv(clean, "data/processed/forest_area_clean.csv")

message("Clean rows: ", nrow(clean),
        " | countries: ", n_distinct(clean$country_code[clean$type == "country"]),
        " | aggregates: ", n_distinct(clean$country_code[clean$type == "aggregate"]),
        " | years: ", min(clean$year), "-", max(clean$year))

# ---- Per-country change table (shared by the map and the bubble chart) ----
# Measure change from each country's first reported year (1990, or later for late
# reporters) to its latest, which maximises coverage.
country_change <- clean %>%
  filter(type == "country") %>%
  group_by(country_code, country_name) %>%
  summarise(
    first_year = min(year),
    first_val  = forest_pct[which.min(year)],
    last_year  = max(year),
    last_val   = forest_pct[which.max(year)],
    .groups    = "drop") %>%
  mutate(change = last_val - first_val)

# ---- Shared theme and palette ----
forest_green  <- c("#f7fcf5", "#c7e9c0", "#74c476", "#31a354", "#006d2c")
region_pal    <- c("#1B9E77","#D95F02","#7570B3","#E7298A","#66A61E",
                   "#1f78b4","#A6761D")
ink <- "#1a1a1a"; subtle <- "grey45"

theme_forest <- function(base_size = 12, base_family = "sans") {
  theme_minimal(base_size = base_size, base_family = base_family) +
    theme(
      plot.title       = element_text(face = "bold", size = rel(1.35), colour = ink,
                                      margin = margin(b = 3)),
      plot.subtitle    = element_text(colour = subtle, size = rel(1.0),
                                      margin = margin(b = 14)),
      plot.caption     = element_text(colour = subtle, size = rel(0.78), hjust = 0,
                                      margin = margin(t = 14)),
      plot.title.position = "plot", plot.caption.position = "plot",
      axis.title       = element_text(colour = "grey30"),
      panel.grid.minor = element_blank(),
      legend.position  = "none",
      plot.margin      = margin(16, 22, 12, 16)
    )
}
cap <- "Source: World Bank, Environment Social & Governance (ESG) data, Forest area (% of land area), AG.LND.FRST.ZS (FAO)."

# ---- Figure 1: time series by region ----
region_codes <- c("EAS","ECS","LCN","MEA","NAC","SAS","SSF")
short_name <- c(EAS = "East Asia & Pacific", ECS = "Europe & Central Asia",
                LCN = "Latin America & Caribbean", MEA = "Middle East & N. Africa†",
                NAC = "North America", SAS = "South Asia", SSF = "Sub-Saharan Africa")

ts_reg <- clean %>% filter(type == "aggregate", country_code %in% region_codes) %>%
  mutate(region = factor(short_name[country_code], levels = unname(short_name)))
ts_wld <- clean %>% filter(country_code == "WLD")
end_lab <- ts_reg %>% group_by(region) %>% filter(year == max(year)) %>% ungroup()
wld_end <- ts_wld %>% filter(year == max(year))

p1 <- ggplot(ts_reg, aes(year, forest_pct, colour = region)) +
  # Two definitional breaks, marked for the reader: 1992 (Europe & Central Asia
  # and World series begin) and 2012 (Sudan and South Sudan first reported).
  geom_vline(xintercept = c(1992, 2012), linetype = "dashed",
             colour = "grey70", linewidth = 0.4) +
  geom_line(data = ts_wld, aes(year, forest_pct), inherit.aes = FALSE,
            colour = "grey55", linetype = "dashed", linewidth = 0.7) +
  geom_text(data = wld_end, aes(year, forest_pct, label = "World"), inherit.aes = FALSE,
            hjust = 0, nudge_x = 0.6, colour = "grey45", size = 3.3, fontface = "italic") +
  geom_line(linewidth = 1.15, lineend = "round") +
  # Small italic labels in the top margin at each marker line (y = Inf keeps the
  # axis range unchanged; clip = "off" lets them sit above the top line).
  annotate("text", x = 1992, y = Inf, vjust = -0.6, hjust = 0,
           label = "1992: Europe & Central Asia and World data begin",
           colour = "grey45", size = 2.7, fontface = "italic") +
  annotate("text", x = 2012, y = Inf, vjust = -0.6, hjust = 0,
           label = "2012: Sudan and South Sudan enter the data",
           colour = "grey45", size = 3, fontface = "italic") +
  ggrepel::geom_text_repel(
    data = end_lab, aes(label = region), hjust = 0, direction = "y",
    nudge_x = 0.8, xlim = c(2023.4, NA),
    size = 3.3, fontface = "bold",
    box.padding = 0.45, point.padding = 0.2,
    force = 1.4, force_pull = 0.5, max.overlaps = Inf,
    min.segment.length = 0, segment.size = 0.3, segment.colour = "grey80",
    seed = 42) +
  scale_colour_manual(values = setNames(region_pal, unname(short_name))) +
  scale_x_continuous(breaks = seq(1990, 2020, 10),
                     expand = expansion(mult = c(0.02, 0.26))) +
  scale_y_continuous(labels = label_number(suffix = "%"),
                     expand = expansion(mult = c(0.04, 0.06))) +
  coord_cartesian(clip = "off") +
  labs(
    title    = "Latin America and Sub-Saharan Africa are losing forest; the rest of the world is not",
    subtitle = "Share of land covered by forest, 1990 to 2022, by world region.",
    x = NULL, y = "Forest area (% of land area)",
    caption  = paste0(cap, "\n† World Bank grouping; includes Afghanistan & Pakistan.")
  ) +
  theme_forest() +
  # Extra space below the subtitle so the top-margin marker labels clear it.
  theme(plot.subtitle = element_text(colour = subtle, size = rel(1.0),
                                     margin = margin(b = 30)))

ggsave("outputs/figures/01_timeseries_forest_by_region.png", p1,
       width = 10, height = 6.2, dpi = 300, bg = "white")

# ---- Figure 2: change map, equal-area ----
world <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf") %>%
  filter(admin != "Antarctica")
# iso_a3_eh is Natural Earth's cleaned ISO3 and matches the World Bank codes
# (plain iso_a3 is "-99" for France, Norway and a few others).
chg_map <- world %>%
  left_join(country_change, by = c("iso_a3_eh" = "country_code"))

chg_breaks <- c(-Inf, -15, -10, -5, -1, 1, 5, 10, Inf)
chg_labels <- c("Below -15", "-15 to -10", "-10 to -5", "-5 to -1", "-1 to +1",
                "+1 to +5", "+5 to +10", "Above +10")
chg_levels <- c(chg_labels, "No data")
chg_map <- chg_map %>%
  mutate(change_band = cut(change, breaks = chg_breaks, labels = chg_labels),
         change_band = factor(ifelse(is.na(change_band), "No data",
                                     as.character(change_band)),
                              levels = chg_levels))

# Diverging palette: brown = loss, teal = gain, grey = no data.
change_pal <- c(
  "Below -15" = "#8c510a", "-15 to -10" = "#bf812d", "-10 to -5" = "#dfc27d",
  "-5 to -1"  = "#f6e8c3", "-1 to +1"   = "#f5f5f5", "+1 to +5"  = "#c7eae5",
  "+5 to +10" = "#80cdc1", "Above +10"  = "#01665e", "No data"   = "#cccccc")

# If the equal-area transform hits a geometry error, retry with the s2 engine off.
eqearth <- "+proj=eqearth +datum=WGS84 +units=m +no_defs"
chg_proj <- tryCatch(
  sf::st_transform(chg_map, crs = eqearth),
  error = function(e) {
    sf::sf_use_s2(FALSE)
    sf::st_transform(chg_map, crs = eqearth)
  })

p2 <- ggplot(chg_proj) +
  geom_sf(aes(fill = change_band), colour = "white", linewidth = 0.08) +
  coord_sf(crs = eqearth) +
  scale_fill_manual(values = change_pal, drop = FALSE,
                    name = "Change since 1990 (percentage points)") +
  labs(
    title    = "Forests are shrinking across the tropics",
    subtitle = "Change in the share of each country's land covered by forest, 1990 to 2023, in percentage points.",
    caption  = paste0("Source: World Bank ESG, Forest area (% of land area), AG.LND.FRST.ZS (FAO).\n",
                      "Change measured from each country's first reported year. ",
                      "Equal Earth projection. Grey means no data, not no change.")) +
  theme_forest() +
  theme(axis.text = element_blank(), panel.grid = element_blank(),
        axis.title = element_blank(), legend.position = "right",
        legend.title = element_text(size = rel(0.8), colour = "grey30"))

ggsave("outputs/figures/02_forest_change_map.png", p2,
       width = 11, height = 6, dpi = 300, bg = "white")

# ---- Figure 3: interactive bubble chart (ggplot + plotly) ----
# One bubble per country: 1990 cover (x) vs change (y). Saved as self-contained HTML.
bubble <- country_change %>%
  mutate(tooltip = paste0(
    country_name,
    "<br>1990: ", round(first_val, 1), "%",
    "<br>Change: ", ifelse(change >= 0, "+", ""), round(change, 1), " pp"))

p3 <- ggplot(bubble, aes(x = first_val, y = change)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey70", linewidth = 0.5) +
  geom_point(aes(size = first_val, fill = change, text = tooltip),
             shape = 21, colour = "white", stroke = 0.3, alpha = 0.85) +
  scale_size_area(max_size = 12, guide = "none") +
  scale_fill_gradient2(low = "#8c510a", mid = "#f5f5f5", high = "#01665e",
                       midpoint = 0, name = "Change (pp)") +
  labs(x = "Forest cover in 1990 (% of land)",
       y = "Change by 2023 (percentage points)") +
  theme_forest() +
  theme(legend.position  = "right",
        panel.grid.major = element_line(colour = "grey92"),
        axis.title       = element_text(colour = "grey30"),
        legend.title     = element_text(size = rel(0.8), colour = "grey30"))

# Set title and subtitle via plotly layout (ggplotly does not carry a ggplot
# subtitle reliably). The `text` aesthetic above drives the hover and triggers a
# harmless "unknown aesthetics: text" note from ggplot.
interactive <- plotly::ggplotly(p3, tooltip = "text") %>%
  plotly::layout(
    title = list(
      text = paste0("<b>Forest loss across countries</b>",
                    "<br><sup>Each bubble is a country, sized by its 1990 forest share</sup>"),
      x = 0.02, xanchor = "left", y = 0.97, yanchor = "top",
      font = list(size = 18, color = ink)),
    margin = list(l = 64, r = 20, t = 74, b = 60),
    paper_bgcolor = "white", plot_bgcolor = "white",
    hoverlabel = list(bgcolor = "white", bordercolor = "grey70",
                      font = list(color = ink))) %>%
  plotly::config(
    displaylogo = FALSE,
    modeBarButtonsToRemove = c("select2d", "lasso2d", "zoomIn2d", "zoomOut2d",
                               "autoScale2d", "toImage",
                               "hoverClosestCartesian", "hoverCompareCartesian"),
    displayModeBar = TRUE)

html_path <- "outputs/interactive/forest_change_bubble.html"
htmlwidgets::saveWidget(
  interactive, file = html_path,
  selfcontained = TRUE, title = "Forest loss across countries")

# selfcontained = TRUE inlines every dependency, so drop the leftover libraries folder.
unlink("outputs/interactive/forest_change_bubble_files", recursive = TRUE)

# plotly's bundled JS carries a couple of em/en dashes internally; strip them so
# the saved HTML has none. Byte-safe read/replace/write keeps the rest and the
# UTF-8 encoding intact; the dash characters are built with intToUtf8() to keep
# this script itself dash-free.
em_dash  <- intToUtf8(8212)   # U+2014
en_dash  <- intToUtf8(8211)   # U+2013
con <- file(html_path, "rb")
html_txt <- readChar(con, file.info(html_path)$size, useBytes = TRUE)
close(con)
Encoding(html_txt) <- "UTF-8"
html_txt <- gsub(em_dash, "-", html_txt, fixed = TRUE)
html_txt <- gsub(en_dash, "-", html_txt, fixed = TRUE)
con <- file(html_path, "wb")
writeBin(charToRaw(enc2utf8(html_txt)), con)
close(con)

message("Done. Figures in outputs/figures/, interactive map in outputs/interactive/.")
