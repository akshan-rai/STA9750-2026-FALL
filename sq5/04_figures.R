# SQ5 figures
library(tidyverse)
library(sf)
library(fs)

DATA_DIR <- path("data", "sq5")
OUT_DIR  <- path("sq5", "output")
d       <- readRDS(path(DATA_DIR, "analysis.rds"))
or_all  <- read_csv(path(OUT_DIR, "odds_ratios.csv"), show_col_types = FALSE)
nbhd    <- read_csv(path(OUT_DIR, "neighborhood_table.csv"), col_types = cols(modzcta = "c"))
modzcta <- st_read(path(DATA_DIR, "modzcta.gpkg"), quiet = TRUE) |> filter(modzcta != "99999")

theme_set(theme_minimal(base_size = 12))

# 1. Odds ratios for neighborhood and road variables (model 3)
p1 <- or_all |>
  filter(model == "m3",
         str_detect(term, "income|density|road_class|speed_cat|lanes_cat|truck_route")) |>
  ggplot(aes(x = odds_ratio, y = fct_rev(term))) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_pointrange(aes(xmin = conf.low, xmax = conf.high)) +
  scale_x_log10() +
  labs(x = "Odds ratio (95% CI)", y = NULL)
ggsave(path(OUT_DIR, "fig1_odds_ratios.png"), p1, width = 7, height = 4.5, dpi = 200)

# 2. Severe/fatal share by neighborhood income quintile
p2 <- d |>
  filter(!is.na(med_income)) |>
  mutate(income_quintile = ntile(med_income, 5)) |>
  group_by(income_quintile) |>
  summarise(n = n(), severe_share = mean(severe), .groups = "drop") |>
  mutate(se = sqrt(severe_share * (1 - severe_share) / n)) |>
  ggplot(aes(x = factor(income_quintile), y = severe_share)) +
  geom_col(fill = "steelblue") +
  geom_errorbar(aes(ymin = severe_share - 1.96 * se, ymax = severe_share + 1.96 * se),
                width = 0.2) +
  scale_y_continuous(labels = scales::percent) +
  labs(x = "Neighborhood median income quintile (1 = lowest)", y = "Severe or fatal share")
ggsave(path(OUT_DIR, "fig2_income_quintile.png"), p2, width = 6, height = 4, dpi = 200)

# 3. Severe/fatal share by road type and speed limit
p3 <- d |>
  filter(!is.na(road_class), !is.na(speed_cat)) |>
  group_by(road_class, speed_cat) |>
  summarise(n = n(), severe_share = mean(severe), .groups = "drop") |>
  ggplot(aes(x = road_class, y = severe_share, fill = speed_cat)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = scales::comma(n)), position = position_dodge(0.9),
            vjust = -0.4, size = 3) +
  scale_y_continuous(labels = scales::percent) +
  labs(x = "Road type", y = "Severe or fatal share", fill = "Posted speed")
ggsave(path(OUT_DIR, "fig3_road_speed.png"), p3, width = 7, height = 4, dpi = 200)

# 4. Map: severe/fatal share by MODZCTA
map_df <- d |>
  filter(!is.na(modzcta)) |>
  group_by(modzcta) |>
  summarise(n = n(), severe_share = mean(severe), .groups = "drop") |>
  filter(n >= 50) |>
  right_join(modzcta, by = "modzcta") |>
  st_as_sf()
p4 <- ggplot(map_df) +
  geom_sf(aes(fill = severe_share), colour = "white", linewidth = 0.1) +
  scale_fill_viridis_c(labels = scales::percent, na.value = "grey90") +
  labs(fill = "Severe or fatal share\n(ZIP areas with 50+ cases)") +
  theme_void()
ggsave(path(OUT_DIR, "fig4_map_severe_share.png"), p4, width = 7, height = 7, dpi = 200)
