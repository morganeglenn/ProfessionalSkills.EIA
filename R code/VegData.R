library(readxl)
library(dplyr)
library(stringr)
library(ggplot2)

#importing and assigning data
path   <- "Veg Copy.xlsx"
sheets <- excel_sheets(path)
has    <- function(x, pattern) str_detect(coalesce(x, ""), regex(pattern, ignore_case = TRUE))

#tidying and reading slope data
read_slope <- function(sheet_pattern, slope_name) {
  sheet <- grep(sheet_pattern, sheets, value = TRUE)[1]
  df <- read_excel(path, sheet = sheet, col_types = "text")
  names(df) <- names(df) %>% str_to_lower() %>%
    str_replace_all("[^a-z0-9]+", "_") %>% str_remove_all("^_+|_+$")
  if (!"featurepoint" %in% names(df)) df$featurepoint <- NA_character_
  df %>% transmute(
    slope         = slope_name,
    event_id      = str_squish(eventid),
    feature_point = featurepoint,
    habitat_raw   = habitat_type,
    sci_raw       = scientificname,
    lat           = suppressWarnings(as.numeric(decimallatitude)),
    lon           = suppressWarnings(as.numeric(decimallongitude)))
}

#correcting spelling errors
sci_fixes <- c(
  "Deschampia"           = "Deschampsia",
  "Vaccinum"             = "Vaccinium",
  "Rhododedron"          = "Rhododendron",
  "Juncus effesus"       = "Juncus effusus",
  "Hypochaeris radicat$" = "Hypochaeris radicata",
  "^Rubus fruticos\\w*"  = "Rubus fruticosus",
  "^Sphagnum.*"          = "Sphagnum spp.")

#combining and cleaning slope data
veg <- bind_rows(read_slope("Occurrences - South", "South"),
                 read_slope("Occurrences - North", "North")) %>%
  mutate(
    ok  = between(lat, 55.4, 55.8) & between(lon, -5.5, -5.0),  
    lat = if_else(ok, lat, NA_real_),
    lon = if_else(ok, lon, NA_real_),
    species = sci_raw %>% str_squish() %>% str_replace_all(sci_fixes) %>% str_to_sentence(),
    habitat_class = case_when(
      has(habitat_raw, "mosaic")         ~ "Mosaic (mixed)",
      has(habitat_raw, "bracken")        ~ "Continuous bracken",
      has(habitat_raw, "woodland")       ~ "Woodland",
      has(habitat_raw, "scrub")          ~ "Scrub",
      has(habitat_raw, "bog")            ~ "Bog",
      has(habitat_raw, "heath|moorland") ~ "Heath / moorland",
      has(habitat_raw, "marsh")          ~ "Marsh / marshy grassland",
      has(habitat_raw, "grassland")      ~ "Grassland",
      TRUE                               ~ "Other"),
    point_id = if_else(slope == "South",
                       paste(slope, event_id, as.integer(as.numeric(feature_point)), sep = "|"),
                       paste(slope, round(lat, 5), round(lon, 5), sep = "|")))

#summarizing slope data
points <- veg %>%
  group_by(slope, point_id) %>%
  summarise(habitat_class = first(habitat_class),
            lat           = first(lat[!is.na(lat)]),
            lon           = first(lon[!is.na(lon)]),
            richness      = n_distinct(species, na.rm = TRUE),
            .groups = "drop") %>%
  filter(richness > 0)     # drops the North point with no species recorded

diversity <- points %>%
  group_by(slope) %>%
  summarise(average = mean(richness), n_points = n(), .groups = "drop") %>%
  left_join(veg %>% filter(!is.na(species)) %>%
              group_by(slope) %>% summarise(total = n_distinct(species)),
            by = "slope") %>%
  mutate(label = paste0(slope, " slope\n", n_points, " sampling points\n",
                        total, " species in total"))

#creating species diversity graph
p_div <- ggplot(diversity, aes(label, average, fill = slope)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = round(average, 1)), vjust = -0.5, size = 6) +
  scale_fill_manual(values = c(North = "#1B9E77", South = "#D95F02"), guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title    = "How many plant species grow in a typical spot?",
       subtitle = "Average number of plant species found at each sampling point",
       x = NULL, y = "Average number of plant species") +
  theme_minimal(base_size = 14) +
  theme(panel.grid.major.x = element_blank())
print(p_div)
ggsave("fig_plant_diversity.png", p_div, width = 7, height = 5, dpi = 300)

#creating veg sampling map
p_map <- points %>%
  filter(!is.na(lat)) %>%
  ggplot(aes(lon, lat, colour = habitat_class, shape = slope)) +
  geom_point(size = 3, alpha = 0.8) +
  coord_quickmap() +
  labs(x = "Longitude", y = "Latitude", colour = "Habitat", shape = "Slope",
       title = "Vegetation sampling points") +
  theme_minimal()
print(p_map)
ggsave("fig_point_map.png", p_map, width = 8, height = 6, dpi = 300)

#analyzing species accumulation
acc <- bind_rows(lapply(c("North", "South"), function(s) {
  m  <- veg %>% filter(slope == s, !is.na(species)) %>% distinct(point_id, species)
  sa <- specaccum(as.matrix(table(m$point_id, m$species)),
                  method = "random", permutations = 100)
  tibble(slope = s, points = sa$sites, mean = sa$richness, sd = sa$sd)
}))

#creating a species accumulation curve model
p_acc <- ggplot(acc, aes(points, mean, colour = slope, fill = slope)) +
  geom_ribbon(aes(ymin = mean - sd, ymax = mean + sd), alpha = 0.2, colour = NA) +
  geom_line() +
  scale_colour_manual(values = c(North = "#1B9E77", South = "#D95F02")) +
  scale_fill_manual(values = c(North = "#1B9E77", South = "#D95F02")) +
  geom_vline(xintercept = min(table(distinct(veg, slope, point_id)$slope)) + 1,
             linetype = "dashed") +
  labs(title = "Species accumulation (dashed line = equal effort)",
       x = "Sampling points", y = "Cumulative species") +
  theme_minimal(base_size = 14)

print(p_acc)
ggsave("fig_species_accumulation.png", p_acc, width = 7, height = 5, dpi = 300)

#creating a graph of native plant cover, rhododendron, and bracken
cover <- veg %>%
  group_by(slope, point_id) %>%
  summarise(Bracken      = any(has(species, "Pteridium")),
            Rhododendron = any(has(species, "Rhododendron")),
            Native       = any(habitat_class %in% c("Woodland", "Scrub", "Bog", "Heath / moorland")),
            .groups = "drop") %>%
  group_by(slope) %>%
  summarise(Bracken = sum(Bracken), Rhododendron = sum(Rhododendron), Native = sum(Native)) %>%
  tidyr::pivot_longer(-slope, names_to = "type", values_to = "n_points")

p_cover <- ggplot(cover, aes(type, n_points, fill = slope)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = c(North = "#1B9E77", South = "#D95F02")) +
  scale_y_continuous(limits = c(0, 30), breaks = seq(0, 30, 10)) +
  labs(title = "Native cover, bracken, and rhododendron by slope",
       x = NULL, y = "Number of sampling points", fill = "Slope") +
  theme_minimal()
print(p_cover)
ggsave("fig_cover_by_slope.png", p_cover, width = 7, height = 5, dpi = 300)
