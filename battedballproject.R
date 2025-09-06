library(dplyr)
library(baseballr)
library(purrr)
library(tidyr)
library(tidyverse)
library(ggplot2)



get_batted_balls_2025 <- function(start_date, end_date) {
  message(paste("Getting data from", start_date, "to", end_date))
  
  tryCatch({
    statcast_search(start_date = start_date,
                    end_date = end_date,
                    player_type = "batter")
  }, error = function(e) {
    message(paste("No data returned from", start_date, "to", end_date))
    return(NULL)
  })
}


start_dates <- seq(as.Date("2025-03-28"), as.Date("2025-08-04"), by = "5 days")
end_dates <- c(start_dates[-1] - 1, as.Date("2025-08-04"))

all_weeks_2025 <- list()

for (i in seq_along(start_dates)) {
  week_data <- get_batted_balls_2025(start_dates[i], end_dates[i])
  if (!is.null(week_data)) {
    all_weeks_2025[[length(all_weeks_2025) + 1]] <- week_data
  }
  Sys.sleep(3)  
}

batted_balls_2025 <- bind_rows(all_weeks_2025)

batted_balls_2025 <- batted_balls_2025 %>% 
  select(release_speed, player_name, events, description, bb_type, game_year, hit_distance_sc, launch_speed, launch_angle, estimated_ba_using_speedangle, bat_speed, swing_length, of_fielding_alignment)

batted_balls_2025 <- batted_balls_2025 %>%
  filter(!is.na(bb_type) & bb_type != "")

batted_balls_2025 <- batted_balls_2025 %>%
  filter(!events %in% c("sac_bunt", "sac_fly", "catcher_interf")) %>%
  mutate(
    effective_ba = case_when(
      events %in% c("single", "double", "triple", "home_run") ~ 1,
      TRUE ~ 0  # 
    )
  )

batted_balls_2025 <- batted_balls_2025 %>%
  rename(expected_ba = estimated_ba_using_speedangle)

batted_balls_2025 %>%
  filter(effective_ba == 1) %>%
  tally()


######################### 2024
######################### 
######################### 
######################### 
######################### 

get_batted_balls_2024 <- function(start_date, end_date) {
  message(paste("Getting data from", start_date, "to", end_date))
  
  tryCatch({
    statcast_search(start_date = start_date,
                    end_date = end_date,
                    player_type = "batter")
  }, error = function(e) {
    message(paste("No data returned from", start_date, "to", end_date))
    return(NULL)
  })
}

start_dates <- seq(as.Date("2024-03-28"), as.Date("2024-10-01"), by = "5 days")
end_dates <- c(start_dates[-1] - 1, as.Date("2024-10-01"))

all_weeks_2024 <- list()

for (i in seq_along(start_dates)) {
  week_data <- get_batted_balls_2024(start_dates[i], end_dates[i])
  if (!is.null(week_data)) {
    all_weeks_2024[[length(all_weeks_2024) + 1]] <- week_data
  }
  Sys.sleep(3)  
}

batted_balls_2024 <- bind_rows(all_weeks_2024)

batted_balls_2024 <- batted_balls_2024 %>% 
  select(release_speed, player_name, events, description, bb_type, game_year, hit_distance_sc, launch_speed, launch_angle, estimated_ba_using_speedangle, bat_speed, swing_length, of_fielding_alignment)

batted_balls_2024 <- batted_balls_2024 %>%
  filter(!is.na(bb_type) & bb_type != "")

batted_balls_2024 <- batted_balls_2024 %>%
  filter(!events %in% c("sac_bunt", "sac_fly", "catcher_interf")) %>%
  mutate(
    effective_ba = case_when(
      events %in% c("single", "double", "triple", "home_run") ~ 1,
      TRUE ~ 0  # 
    )
  )

batted_balls_2024 <- batted_balls_2024 %>%
  rename(expected_ba = estimated_ba_using_speedangle)

######################### 2023
######################### 
######################### 
######################### 
######################### 

get_batted_balls_2023 <- function(start_date, end_date) {
  message(paste("Getting data from", start_date, "to", end_date))
  
  tryCatch({
    statcast_search(start_date = start_date,
                    end_date = end_date,
                    player_type = "batter")
  }, error = function(e) {
    message(paste("No data returned from", start_date, "to", end_date))
    return(NULL)
  })
}

start_dates <- seq(as.Date("2023-03-28"), as.Date("2023-10-01"), by = "5 days")
end_dates <- c(start_dates[-1] - 1, as.Date("2023-10-01"))

all_weeks_2023 <- list()

for (i in seq_along(start_dates)) {
  week_data <- get_batted_balls_2023(start_dates[i], end_dates[i])
  if (!is.null(week_data)) {
    all_weeks_2023[[length(all_weeks_2023) + 1]] <- week_data
  }
  Sys.sleep(3)  
}

batted_balls_2023 <- bind_rows(all_weeks_2023)

batted_balls_2023 <- batted_balls_2023 %>% 
  select(release_speed, player_name, events, description, bb_type, game_year, hit_distance_sc, launch_speed, launch_angle, estimated_ba_using_speedangle, bat_speed, swing_length, of_fielding_alignment)

batted_balls_2023 <- batted_balls_2023 %>%
  filter(!is.na(bb_type) & bb_type != "")

batted_balls_2023 <- batted_balls_2023 %>%
  filter(!events %in% c("sac_bunt", "sac_fly", "catcher_interf")) %>%
  mutate(
    effective_ba = case_when(
      events %in% c("single", "double", "triple", "home_run") ~ 1,
      TRUE ~ 0  # 
    )
  )

batted_balls_2023 <- batted_balls_2023 %>%
  rename(expected_ba = estimated_ba_using_speedangle)

######################### 2022
######################### 
######################### 
######################### 
######################### 

get_batted_balls_2022 <- function(start_date, end_date) {
  message(paste("Getting data from", start_date, "to", end_date))
  
  tryCatch({
    statcast_search(start_date = start_date,
                    end_date = end_date,
                    player_type = "batter")
  }, error = function(e) {
    message(paste("No data returned from", start_date, "to", end_date))
    return(NULL)
  })
}

start_dates <- seq(as.Date("2022-03-28"), as.Date("2022-10-01"), by = "5 days")
end_dates <- c(start_dates[-1] - 1, as.Date("2022-10-01"))

all_weeks_2022 <- list()

for (i in seq_along(start_dates)) {
  week_data <- get_batted_balls_2022(start_dates[i], end_dates[i])
  if (!is.null(week_data)) {
    all_weeks_2022[[length(all_weeks_2022) + 1]] <- week_data
  }
  Sys.sleep(3)  
}

batted_balls_2022 <- bind_rows(all_weeks_2022)

batted_balls_2022 <- batted_balls_2022 %>% 
  select(release_speed, player_name, events, description, bb_type, game_year, hit_distance_sc, launch_speed, launch_angle, estimated_ba_using_speedangle, bat_speed, swing_length, of_fielding_alignment)

batted_balls_2022 <- batted_balls_2022 %>%
  filter(!is.na(bb_type) & bb_type != "")

batted_balls_2022 <- batted_balls_2022 %>%
  filter(!events %in% c("sac_bunt", "sac_fly", "catcher_interf")) %>%
  mutate(
    effective_ba = case_when(
      events %in% c("single", "double", "triple", "home_run") ~ 1,
      TRUE ~ 0  # 
    )
  )

batted_balls_2022 <- batted_balls_2022 %>%
  rename(expected_ba = estimated_ba_using_speedangle)

######################### 2021
######################### 
######################### 
######################### 
######################### 

get_batted_balls_2021 <- function(start_date, end_date) {
  message(paste("Getting data from", start_date, "to", end_date))
  
  tryCatch({
    statcast_search(start_date = start_date,
                    end_date = end_date,
                    player_type = "batter")
  }, error = function(e) {
    message(paste("No data returned from", start_date, "to", end_date))
    return(NULL)
  })
}

start_dates <- seq(as.Date("2021-03-28"), as.Date("2021-10-01"), by = "5 days")
end_dates <- c(start_dates[-1] - 1, as.Date("2021-10-01"))

all_weeks_2021 <- list()

for (i in seq_along(start_dates)) {
  week_data <- get_batted_balls_2021(start_dates[i], end_dates[i])
  if (!is.null(week_data)) {
    all_weeks_2021[[length(all_weeks_2021) + 1]] <- week_data
  }
  Sys.sleep(3)  
}

batted_balls_2021 <- bind_rows(all_weeks_2021)

batted_balls_2021 <- batted_balls_2021 %>% 
  select(release_speed, player_name, events, description, bb_type, game_year, hit_distance_sc, launch_speed, launch_angle, estimated_ba_using_speedangle, bat_speed, swing_length, of_fielding_alignment)

batted_balls_2021 <- batted_balls_2021 %>%
  filter(!is.na(bb_type) & bb_type != "")

batted_balls_2021 <- batted_balls_2021 %>%
  filter(!events %in% c("sac_bunt", "sac_fly", "catcher_interf")) %>%
  mutate(
    effective_ba = case_when(
      events %in% c("single", "double", "triple", "home_run") ~ 1,
      TRUE ~ 0  # 
    )
  )

batted_balls_2021 <- batted_balls_2021 %>%
  rename(expected_ba = estimated_ba_using_speedangle)

######################### 2020
######################### 
######################### 
######################### 
######################### 

get_batted_balls_2020 <- function(start_date, end_date) {
  message(paste("Getting data from", start_date, "to", end_date))
  
  tryCatch({
    statcast_search(start_date = start_date,
                    end_date = end_date,
                    player_type = "batter")
  }, error = function(e) {
    message(paste("No data returned from", start_date, "to", end_date))
    return(NULL)
  })
}

start_dates <- seq(as.Date("2020-03-28"), as.Date("2020-10-01"), by = "5 days")
end_dates <- c(start_dates[-1] - 1, as.Date("2020-10-01"))

all_weeks_2020 <- list()

for (i in seq_along(start_dates)) {
  week_data <- get_batted_balls_2020(start_dates[i], end_dates[i])
  if (!is.null(week_data)) {
    all_weeks_2020[[length(all_weeks_2020) + 1]] <- week_data
  }
  Sys.sleep(3)
}

library(purrr)

map(all_weeks_2020, ~ class(.x$player_name))

batted_balls_2020 <- bind_rows(all_weeks_2020[23:38])

batted_balls_2020 <- batted_balls_2020 %>% 
  select(release_speed, player_name, events, description, bb_type, game_year, hit_distance_sc, launch_speed, launch_angle, estimated_ba_using_speedangle, bat_speed, swing_length, of_fielding_alignment)

batted_balls_2020 <- batted_balls_2020 %>%
  filter(!is.na(bb_type) & bb_type != "")

batted_balls_2020 <- batted_balls_2020 %>%
  filter(!events %in% c("sac_bunt", "sac_fly", "catcher_interf")) %>%
  mutate(
    effective_ba = case_when(
      events %in% c("single", "double", "triple", "home_run") ~ 1,
      TRUE ~ 0
    )
  )

batted_balls_2020 <- batted_balls_2020 %>%
  rename(expected_ba = estimated_ba_using_speedangle)

######################### 2019
######################### 
######################### 
######################### 
######################### 

get_batted_balls_2019 <- function(start_date, end_date) {
  message(paste("Getting data from", start_date, "to", end_date))
  
  tryCatch({
    statcast_search(start_date = start_date,
                    end_date = end_date,
                    player_type = "batter")
  }, error = function(e) {
    message(paste("No data returned from", start_date, "to", end_date))
    return(NULL)
  })
}

start_dates <- seq(as.Date("2019-03-28"), as.Date("2019-10-01"), by = "5 days")
end_dates <- c(start_dates[-1] - 1, as.Date("2019-10-01"))

all_weeks_2019 <- list()

for (i in seq_along(start_dates)) {
  week_data <- get_batted_balls_2019(start_dates[i], end_dates[i])
  if (!is.null(week_data)) {
    all_weeks_2019[[length(all_weeks_2019) + 1]] <- week_data
  }
  Sys.sleep(3)  
}

batted_balls_2019 <- bind_rows(all_weeks_2019)

batted_balls_2019 <- batted_balls_2019 %>% 
  select(release_speed, player_name, events, description, bb_type, game_year, hit_distance_sc, launch_speed, launch_angle, estimated_ba_using_speedangle, bat_speed, swing_length, of_fielding_alignment)

batted_balls_2019 <- batted_balls_2019 %>%
  filter(!is.na(bb_type) & bb_type != "")

batted_balls_2019 <- batted_balls_2019 %>%
  filter(!events %in% c("sac_bunt", "sac_fly", "catcher_interf")) %>%
  mutate(
    effective_ba = case_when(
      events %in% c("single", "double", "triple", "home_run") ~ 1,
      TRUE ~ 0  # 
    )
  )

batted_balls_2019 <- batted_balls_2019 %>%
  rename(expected_ba = estimated_ba_using_speedangle)

######################### 2018
######################### 
######################### 
######################### 
######################### 

get_batted_balls_2018 <- function(start_date, end_date) {
  message(paste("Getting data from", start_date, "to", end_date))
  
  tryCatch({
    statcast_search(start_date = start_date,
                    end_date = end_date,
                    player_type = "batter")
  }, error = function(e) {
    message(paste("No data returned from", start_date, "to", end_date))
    return(NULL)
  })
}

start_dates <- seq(as.Date("2018-03-28"), as.Date("2018-10-01"), by = "5 days")
end_dates <- c(start_dates[-1] - 1, as.Date("2018-10-01"))

all_weeks_2018 <- list()

for (i in seq_along(start_dates)) {
  week_data <- get_batted_balls_2018(start_dates[i], end_dates[i])
  if (!is.null(week_data)) {
    all_weeks_2018[[length(all_weeks_2018) + 1]] <- week_data
  }
  Sys.sleep(3)  
}

batted_balls_2018 <- bind_rows(all_weeks_2018)

batted_balls_2018 <- batted_balls_2018 %>% 
  select(release_speed, player_name, events, description, bb_type, game_year, hit_distance_sc, launch_speed, launch_angle, estimated_ba_using_speedangle, bat_speed, swing_length, of_fielding_alignment)

batted_balls_2018 <- batted_balls_2018 %>%
  filter(!is.na(bb_type) & bb_type != "")

batted_balls_2018 <- batted_balls_2018 %>%
  filter(!events %in% c("sac_bunt", "sac_fly", "catcher_interf")) %>%
  mutate(
    effective_ba = case_when(
      events %in% c("single", "double", "triple", "home_run") ~ 1,
      TRUE ~ 0  # 
    )
  )

batted_balls_2018 <- batted_balls_2018 %>%
  rename(expected_ba = estimated_ba_using_speedangle)

######################### 2017
######################### 
######################### 
######################### 
######################### 

get_batted_balls_2017 <- function(start_date, end_date) {
  message(paste("Getting data from", start_date, "to", end_date))
  
  tryCatch({
    statcast_search(start_date = start_date,
                    end_date = end_date,
                    player_type = "batter")
  }, error = function(e) {
    message(paste("No data returned from", start_date, "to", end_date))
    return(NULL)
  })
}

start_dates <- seq(as.Date("2017-03-28"), as.Date("2017-10-01"), by = "5 days")
end_dates <- c(start_dates[-1] - 1, as.Date("2017-10-01"))

all_weeks_2017 <- list()

for (i in seq_along(start_dates)) {
  week_data <- get_batted_balls_2017(start_dates[i], end_dates[i])
  if (!is.null(week_data)) {
    all_weeks_2017[[length(all_weeks_2017) + 1]] <- week_data
  }
  Sys.sleep(3)  
}

batted_balls_2017 <- bind_rows(all_weeks_2017)

batted_balls_2017 <- batted_balls_2017 %>% 
  select(release_speed, player_name, events, description, bb_type, game_year, hit_distance_sc, launch_speed, launch_angle, estimated_ba_using_speedangle, bat_speed, swing_length, of_fielding_alignment)

batted_balls_2017 <- batted_balls_2017 %>%
  filter(!is.na(bb_type) & bb_type != "")

batted_balls_2017 <- batted_balls_2017 %>%
  filter(!events %in% c("sac_bunt", "sac_fly", "catcher_interf")) %>%
  mutate(
    effective_ba = case_when(
      events %in% c("single", "double", "triple", "home_run") ~ 1,
      TRUE ~ 0  # 
    )
  )

batted_balls_2017 <- batted_balls_2017 %>%
  rename(expected_ba = estimated_ba_using_speedangle)

######################### 2016
######################### 
######################### 
######################### 
######################### 

get_batted_balls_2016 <- function(start_date, end_date) {
  message(paste("Getting data from", start_date, "to", end_date))
  
  tryCatch({
    statcast_search(start_date = start_date,
                    end_date = end_date,
                    player_type = "batter")
  }, error = function(e) {
    message(paste("No data returned from", start_date, "to", end_date))
    return(NULL)
  })
}

start_dates <- seq(as.Date("2016-03-28"), as.Date("2016-10-01"), by = "5 days")
end_dates <- c(start_dates[-1] - 1, as.Date("2016-10-01"))

all_weeks_2016 <- list()

for (i in seq_along(start_dates)) {
  week_data <- get_batted_balls_2016(start_dates[i], end_dates[i])
  if (!is.null(week_data)) {
    all_weeks_2016[[length(all_weeks_2016) + 1]] <- week_data
  }
  Sys.sleep(3)  
}

batted_balls_2016 <- bind_rows(all_weeks_2016)

batted_balls_2016 <- batted_balls_2016 %>% 
  select(release_speed, player_name, events, description, bb_type, game_year, hit_distance_sc, launch_speed, launch_angle, estimated_ba_using_speedangle, bat_speed, swing_length, of_fielding_alignment)

batted_balls_2016 <- batted_balls_2016 %>%
  filter(!is.na(bb_type) & bb_type != "")

batted_balls_2016 <- batted_balls_2016 %>%
  filter(!events %in% c("sac_bunt", "sac_fly", "catcher_interf")) %>%
  mutate(
    effective_ba = case_when(
      events %in% c("single", "double", "triple", "home_run") ~ 1,
      TRUE ~ 0  # 
    )
  )

batted_balls_2016 <- batted_balls_2016 %>%
  rename(expected_ba = estimated_ba_using_speedangle)

#######################
#######################
#######################
#######################

batted_balls_2016 <- batted_balls_2016 %>% mutate(year = 2016)
batted_balls_2017 <- batted_balls_2017 %>% mutate(year = 2017)
batted_balls_2018 <- batted_balls_2018 %>% mutate(year = 2018)
batted_balls_2019 <- batted_balls_2019 %>% mutate(year = 2019)
batted_balls_2020 <- batted_balls_2020 %>% mutate(year = 2020)
batted_balls_2021 <- batted_balls_2021 %>% mutate(year = 2021)
batted_balls_2022 <- batted_balls_2022 %>% mutate(year = 2022)
batted_balls_2023 <- batted_balls_2023 %>% mutate(year = 2023)
batted_balls_2024 <- batted_balls_2024 %>% mutate(year = 2024)
batted_balls_2025 <- batted_balls_2025 %>% mutate(year = 2025)

batted_balls_all <- bind_rows(
  batted_balls_2017,
  batted_balls_2018,
  batted_balls_2019,
  batted_balls_2020,
  batted_balls_2021,
  batted_balls_2022,
  batted_balls_2023,
  batted_balls_2024,
  batted_balls_2025
)

########################## Graph 1


bbtype_delta <- batted_balls_all %>%
  group_by(bb_type, year) %>%
  summarise(actual_BA = mean(effective_ba, na.rm = TRUE),
            xBA = mean(expected_ba, na.rm = TRUE),
            .groups = "drop") %>%
  mutate(delta = actual_BA - xBA,
         bb_type = recode(bb_type,
                          "fly_ball" = "Fly Ball",
                          "ground_ball" = "Ground Ball",
                          "line_drive" = "Line Drive",
                          "popup" = "Pop Up"))

bbtype_summary <- bbtype_delta %>%
  mutate(year_group = ifelse(year == 2025, "2025", "2017–2024")) %>%
  group_by(bb_type, year_group) %>%
  summarise(delta = mean(delta, na.rm = TRUE), .groups = "drop") %>%
  tidyr::pivot_wider(names_from = year_group, values_from = delta) %>%
  mutate(diff = `2025` - `2017–2024`)

bbtype_plot <- bbtype_delta %>%
  mutate(year_group = ifelse(year == 2025, "2025", "2017–2024")) %>%
  group_by(bb_type, year_group) %>%
  summarise(delta = mean(delta, na.rm = TRUE), .groups = "drop")

ggplot(bbtype_plot, aes(x = bb_type, y = delta, fill = year_group)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = c("2017–2024" = "gray", "2025" = "#F76900")) +
  labs(
    title = "Actual - Expected BA by Batted Ball Type",
    x = "Batted Ball Type", y = "Delta (Actual - xBA)", fill = "Year"
  ) +
  theme_minimal()

###################### Graph 2

thresholds <- seq(0.01, 0.99, by = 0.01)

get_non_hit_rate <- function(data, label) {
  map_dfr(thresholds, function(x) {
    filtered <- data %>% filter(expected_ba >= x)
    total <- nrow(filtered)
    not_hit <- sum(filtered$effective_ba == 0, na.rm = TRUE)
    
    tibble(
      threshold = x,
      not_hit_pct = ifelse(total > 0, not_hit / total, NA),
      group = label
    )
  })
}

data_2025 <- batted_balls_all %>% 
  filter(year == 2025, bb_type %in% c("fly_ball"))

data_prior <- batted_balls_all %>% 
  filter(year < 2025, bb_type %in% c("fly_ball"))

curve_2025 <- get_non_hit_rate(data_2025, "2025")
curve_prior <- get_non_hit_rate(data_prior, "2017–2024")

curve_data <- bind_rows(curve_2025, curve_prior) %>%
  mutate(hit_rate = 1 - not_hit_pct)

ggplot(curve_data, aes(x = threshold, y = hit_rate, color = group)) +
  geom_line(size = 1.25) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_color_manual(values = c("2017–2024" = "gray", "2025" = "#F76900")) +
  labs(
    title = "Hit Rate on Fly Balls xBA Threshold",
    subtitle = "Fly Balls with expected BA ≥ threshold (2025 vs 2017–2024)",
    x = "xBA Threshold",
    y = "Hit Rate",
    color = "Year"
  ) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "top")

########################## Graph 3

flyballs <- batted_balls_all %>%
  filter(bb_type == "fly_ball", !is.na(launch_speed), !is.na(launch_angle), !is.na(effective_ba)) %>%
  mutate(
    is_2025 = if_else(year == 2025, 1, 0)
  )

model <- glm(effective_ba ~ launch_speed + launch_angle + is_2025,
             data = flyballs, 
             family = binomial())

summary(model)

flyballs <- flyballs %>%
  filter(launch_angle >= 25, launch_angle <= 50)

train_data <- flyballs %>%
  filter(is_2025 == 0,
         !is.na(launch_speed),
         !is.na(launch_angle),
         !is.na(hit_distance_sc))

initial_model <- gam(hit_distance_sc ~ te(launch_speed, launch_angle),
                     data = train_data,
                     method = "REML")

train_data$predicted_distance <- predict(initial_model, newdata = train_data)
train_data$residual_distance <- train_data$hit_distance_sc - train_data$predicted_distance

train_data_clean <- train_data %>%
  filter(abs(residual_distance) <= 100)

final_model <- gam(hit_distance_sc ~ te(launch_speed, launch_angle) + s(launch_angle, bs = "cs"),
                   data = train_data_clean,
                   method = "REML")

test_data <- flyballs %>%
  filter(year == 2025,
         !is.na(launch_speed),
         !is.na(launch_angle),
         !is.na(hit_distance_sc)) %>%
  filter(!(player_name == "Thaiss, Matt" & 
             launch_speed >= 100.8 & launch_speed <= 101.0 &
             launch_angle >= 39 & launch_angle <= 41 &
             hit_distance_sc <= 200))

test_data$predicted_distance <- predict(final_model, newdata = test_data)
test_data$residual_distance <- test_data$hit_distance_sc - test_data$predicted_distance

train_data <- train_data %>%
  mutate(group = "2017-2024")

test_data <- test_data %>%
  mutate(group = "2025")

combined_resid <- bind_rows(train_data, test_data)

ggplot(combined_resid, aes(x = residual_distance, color = group, fill = group)) +
  geom_density(alpha = 0.3, size = 1.2) +
  scale_color_manual(values = c("2017-2024" = "gray", "2025" = "#F76900")) +
  scale_fill_manual(values = c("2017-2024" = "gray", "2025" = "#F76900")) +
  scale_x_continuous(limits = c(-50, 50)) +
  labs(
    title = "Distribution of Residual Fly Ball Distances",
    subtitle = "Comparing training (2017–2024) vs test (2025) data",
    x = "Residual Distance (ft)",
    y = "Density",
    color = "Year Group",
    fill = "Year Group"
  ) +
  theme_minimal(base_size = 14)

####################### Graph 4

curve_data %>%
  filter(threshold >= 0.9) %>% 
  select(threshold, group, hit_rate) %>%
  pivot_wider(
    names_from = group,
    values_from = hit_rate
  ) %>%
  arrange(threshold) %>%
  mutate(
    threshold = round(threshold, 2),
    delta = (`2025` - `2017–2024`) / `2017–2024`
  ) %>%
  gt(rowname_col = "threshold") %>%
  fmt_percent(
    columns = c(`2017–2024`, `2025`),
    decimals = 1
  ) %>%
  fmt_percent(
    columns = delta,
    decimals = 1
  ) %>%
  tab_header(
    title = "Average Hit Rate by xBA Threshold",
    subtitle = "Fly Balls with xBA ≥ threshold"
  ) %>%
  cols_label(
    threshold = "xBA Threshold",
    `2017–2024` = "2017–2024",
    `2025` = "2025",
    delta = html("Δ (%)")
  ) %>%
  cols_move(columns = `2025`, after = `2017–2024`) %>%  
  cols_move(columns = delta, after = `2025`) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_column_labels(everything())
  ) %>%
  tab_style(
    style = list(
      cell_fill(color = "lightcoral"),
      cell_text(color = "white", weight = "bold")
    ),
    locations = cells_body(columns = delta)
  ) %>%
  tab_options(
    table.font.size = 14,
    row.striping.include_table_body = TRUE,
    row.striping.background_color = "rgba(0,0,0,0.03)"
  ) %>%
  cols_align(align = "center", columns = everything())