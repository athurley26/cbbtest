library(hoopR)
library(ncaahoopR)
library(tidyverse)
library(purrr)
library(dplyr)
library(ggplot2)
library(ggimage)
library(forcats)
library(httr)
library(cbbdata)
library(toRvik)

#for tomorrow: adjust names in trank_data to match final_rankings, plot data (efficiency and fun), and make post on reddit.

setwd("C:/Users/adamt/OneDrive/Desktop/CBB")

cbd_create_account(username = "athurley", email = "adam.thurley3@gmail.com", password = "Gbr!2025!Rbg680", confirm_password = "Gbr!2025!Rbg680")
cbd_login(username = "athurley", password = "Gbr!2025!Rbg680")

full_schedule <- load_mbb_schedule(seasons = 2026) #load full 2026 schedule

mbb_game_ids <- full_schedule %>%
  filter(status_type_state == "post") %>%
  pull(game_id) %>%
  unique()

safe_gei <- safely(game_excitement_index, otherwise = NA)

major_confs <- c("ACC", "Big East", "Big 10", "Big 12", "SEC")

target_teams <- ncaa_colors %>%
  filter(conference %in% major_confs) %>%
  pull(espn_name)

all_major_games <- map_df(target_teams, ~get_schedule(.x)) %>%
  filter(!is.na(team_score)) %>%
  distinct(game_id, .keep_all = T)

gei_results <- all_major_games %>%
  mutate(gei = map_dbl(game_id, ~{
    Sys.sleep(0.2)
    res <- safe_gei(.x)
    return(res$result)
  }))

master_schedule <- map_df(target_teams, ~{
  sched <- get_schedule(.x)
  if(nrow(sched) > 0) {
    sched$team <- .x
  }
  return(sched)
}) %>%
  filter(!is.na(team_score)) %>%
  dplyr::select(c(game_id, team)) %>%
  left_join(gei_results, by = "game_id") %>%
  filter(!is.na(gei))

final_rankings <- master_schedule %>%
  group_by(team) %>%
  summarise(
    avg_gei = mean(gei),
    games = n(),
    thrillers = sum(gei > 4)
  ) %>%
  arrange(desc(avg_gei))

graphics <- ncaa_colors %>%
  dplyr::select(c(ncaa_name, primary_color)) %>%
  mutate(ncaa_name = case_when(ncaa_name == "Oklahoma St." ~ "Oklahoma State",
                               ncaa_name == "Arizona St." ~ "Arizona State",
                               ncaa_name == "Southern California" ~ "USC",
                               ncaa_name == "Mississippi St." ~ "Miss St",
                               ncaa_name == "Miami (FL)" ~ "Miami",
                               ncaa_name == "Ohio St." ~ "Ohio State",
                               ncaa_name == "St. John's (NY)" ~ "St John's",
                               ncaa_name == "California" ~ "Cal",
                               ncaa_name == "Kansas St." ~ "Kansas State",
                               ncaa_name == "Florida St." ~ "Florida State",
                               ncaa_name == "North Carolina" ~ "UNC",
                               ncaa_name == "Penn St." ~ "Penn State",
                               ncaa_name == "Michigan St." ~ "Michigan State",
                               ncaa_name == "Pittsburgh" ~ "Pitt",
                               ncaa_name == "Virginia" ~ "UVA",
                               ncaa_name == "Iowa St." ~ "Iowa State",
                               .default = ncaa_name)) 

master_ids <- ids %>%
  select(team = team, id = id) %>%
  # Manual fixes for common name mismatches
  mutate(team = case_when(
    team == "Connecticut" ~ "UConn",
    team == "Mississippi State" ~ "Miss St",
    team == "North Carolina" ~ "UNC",
    team == "North Carolina State" ~ "NC State",
    team == "Virginia" ~ "UVA",
    TRUE ~ team
  ))

final_rankings_graphics <- final_rankings %>%
  left_join(master_ids, by = "team") %>%
  mutate(logo_url = paste0("https://a.espncdn.com/i/teamlogos/ncaa/500/", id, ".png")) %>%
  left_join(graphics, by = c("team" = "ncaa_name"))


top_20_graphic <- final_rankings_graphics %>%
  head(20) %>%
  ggplot(aes(x = fct_reorder(team, -avg_gei), y = avg_gei)) +
  geom_col(aes(fill = primary_color), color = "black", width = 0.7, alpha = 0.9) +
  geom_image(aes(image = logo_url, y = avg_gei + 0.05), size = 0.05) + 
  geom_text(aes(label = round(avg_gei, 2)), vjust = 1.5, color = "white", fontface = "bold", size = 4) +
  scale_fill_identity() + 
  coord_cartesian(ylim = c(3.3, 4.4)) + 
  labs(
    title = "The Cardiac Rankings: Most Exciting Major Conference Teams",
    subtitle = "Ranked by Average Game Excitement Index (2025-26 Season)",
    x = "",
    y = "Average Game Excitement Score",
    caption = "Data: ncaahoopR | R package and GEI Metric: Luke Benz | Logos: ESPN"
  ) +
  theme_minimal() + 
  theme(
    axis.text.x = element_blank(),
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold", size = 18),
    plot.subtitle = element_text(size = 12, color = "gray30"),
    axis.title.y = element_text(margin = margin(r = 15))
  )
  
ggsave("ncaa_excitement_rankings.png", width = 14, height = 8, dpi = 300)

trank_live <- read_csv("2026_team_results.csv")

trank_data <- trank_live %>%
  dplyr::select(team, barthag, FUN) %>%
  mutate(team = case_when(team == "Arizona St." ~ "Arizona State",
                          team == "California" ~ "Cal",
                          team == "Florida St." ~ "Florida State",
                          team == "Iowa St." ~ "Iowa State",
                          team == "Kansas St." ~ "Kansas State",
                          team == "Miami FL" ~ "Miami",
                          team == "Michigan St." ~ "Michigan State",
                          team == "Mississippi St." ~ "Miss St",
                          team == "N.C. State" ~ "NC State",
                          team == "Ohio St." ~ "Ohio State",
                          team == "Oklahoma St." ~ "Oklahoma State",
                          team == "Mississippi" ~ "Ole Miss",
                          team == "Penn St." ~ "Penn State",
                          team == "Pittsburgh" ~ "Pitt",
                          team == "St. John's" ~ "St John's",
                          team == "Connecticut" ~ "UConn",
                          team == "North Carolina" ~ "UNC",
                          team == "Virginia" ~ "UVA",
                          .default = team))

final_rankings_efficiency <- final_rankings_graphics %>%
  left_join(trank_data, by = "team")

mean_gei <- mean(final_rankings_efficiency$avg_gei) #mean GEI
mean_barthag <- mean(final_rankings_efficiency$barthag) #mean efficiency
vertex_x <- 0.74
vertex_y <- predict(quadratic_model, newdata = data.frame(barthag = vertex_x))

quadratic_model <- lm(avg_gei ~ poly(barthag, 2, raw = T), data = final_rankings_efficiency)

summary(quadratic_model)

linear_model <- lm(avg_gei ~ barthag, data = final_rankings_efficiency)

anova(linear_model, quadratic_model)

final_rankings_efficiency <- final_rankings_efficiency %>%
  mutate(predicted_gei = predict(quadratic_model),
         residual = avg_gei - predicted_gei)

overperformers <- final_rankings_efficiency %>%
  arrange(desc(residual)) %>%
  head(5)

gei_v_efficiency <- ggplot(final_rankings_efficiency, aes(x = barthag, y = avg_gei)) +
  annotate("rect", xmin = 0.68, xmax = 0.80, ymin = -Inf, ymax = Inf, fill = "orange", alpha = 0.1) +
  stat_smooth(method = "lm", formula = y ~ poly(x, 2), color = "black", alpha = 0.1, linewidth = 1, se = FALSE) +
  annotate("curve", x = 0.65, y = 4.2, xend = vertex_x, yend = vertex_y + 0.1, curvature = -0.3, arrow = arrow(length = unit(2, "mm"))) + 
  annotate("text", x = 0.64, y = 4.2, label = "The Chaos Apex\n(Peak Competitive Parity)", fontface = "bold", hjust = 1) + 
  geom_vline(xintercept = mean_barthag, linetype = "dashed", color = "gray60", alpha = 0.7) + 
  geom_hline(yintercept = mean_gei, linetype = "dashed", color = "gray60", alpha = 0.7) +
  geom_image(aes(image = logo_url), size = 0.045) + 
  annotate("text", x = 0.98, y = 4.3, label = "Good & Chaotic", color = "darkgreen", fontface = "bold", hjust = 1) +
  annotate("text", x = 0.55, y = 4.3, label = "The Heart Attack Tier", color = "darkred", fontface = "bold", hjust = 0) +
  annotate("text", x = 0.98, y = 2.7, label = "Clinical & Boring", color = "blue", fontface = "bold", hjust = 1) +
  annotate("text", x = 0.55, y = 2.7, label = "The Basement", color = "gray40", fontface = "bold", hjust = 0) +
  geom_text(data = overperformers[1,], aes(label = paste(team, "(Main Character)")), vjust = -2, fontface = "italic", size = 3) + 
  labs(
    title = "Stress vs. Success: 2025-26 Season",
    subtitle = "Efficiency (Torvik) vs. Average Game Excitement (ncaahoopR)",
    x = "Bart Torvik BARTHAG (More Efficient →)",
    y = "Average GEI (More Chaos →)",
    caption = "Data: ncaahoopR | Bart Torvik | ESPN"
  ) + 
  theme_minimal() + 
  theme(plot.title = element_text(size = 18, face = "bold"),
        axis.title = element_text(face = "bold"),
        panel.grid.minor = element_blank(),
        axis.title.y = element_text(margin = margin(r = 15)))

gei_v_efficiency

ggsave("gei_v_efficiency.png", width = 14, height = 8, dpi = 300)
