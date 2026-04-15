library(tidyverse)


# Pivot example -----------------------------------------------------------

kelp_forest_cover <- read_csv("data/kelp_forest_cover.csv")

ggplot(kelp_forest_cover, aes(group, percent_cover, fill = site)) +
  geom_boxplot() +
  theme_bw()

kelp_forest_wider <- kelp_forest_cover |>
  pivot_wider(names_from = group, values_from = percent_cover)

ggplot(kelp_forest_wider, aes(ALGAE, INVERT, color = site)) +
  geom_point() +
  theme_bw()


# Dates -------------------------------------------------------------------

# These dates are strings
sst <- tibble(survey_date = c("5/6/2021", "7/3/2022", "6/28/2023"),
              temp_c = c(14.1, 17.9, 15.2))

# They don't plot right
ggplot(sst, aes(survey_date, temp_c)) +
  geom_line()

# After converting to dates, R knows how to plot them
sst |>
  mutate(survey_date = as_date(survey_date, format = "%m/%d/%Y")) |>
  ggplot(aes(survey_date, temp_c)) +
  geom_line()


# Datetimes ---------------------------------------------------------------

# Dates and times are in separate columns
tides <- read_csv("data/tides.csv")
tides

# Combine using paste() and convert to datetime
tides2 <- tides |>
  mutate(datetime_str = paste(date, time),
         datetime = as_datetime(datetime_str,
                                format = "%m/%d/%y %H:%M:%S"))
glimpse(tides2)

# R knows how to plot datetime correctly, but not datetime_str
ggplot(tides2, aes(datetime_str, tide_m)) +
  geom_line()
ggplot(tides2, aes(datetime, tide_m)) +
  geom_line()


# Extract components ------------------------------------------------------

tides3 <- tides2 |>
  mutate(tide_yday = yday(datetime),
         tide_hour = hour(datetime))
view(tides3)

# Your turn ---------------------------------------------------------------

# Read chlorophyll data, convert date and time to datetime, and add a variable
# containing the month
chl_a <- read_csv("data/bottles.csv") |>
  mutate(bottle_datetime = as_datetime(paste(bottle_date, bottle_time),
                                       format = "%m/%d/%Y %H %M"),
         bottle_month = month(bottle_datetime))
# Plot chlorophyll over datetime
ggplot(chl_a, aes(bottle_datetime, chl_a_ug_l)) +
  geom_line()
# Plot chlorophyll over months
ggplot(chl_a, aes(bottle_month, chl_a_ug_l)) +
  geom_line()

# Left join ---------------------------------------------------------------

# Underwater surveys
diver_log <- read_csv("data/diver_log.csv")
transect_log <- read_csv("data/transect_log.csv")
view(diver_log)
view(transect_log)

# Who saw the most total fish?
left_join(transect_log, diver_log, by = "transect_id")
left_join(transect_log, diver_log, by = "transect_id") |>
  group_by(diver) |>
  summarize(total_fish = sum(n_seen))

# Join on multiple keys
diver_log2 <- read_csv("data/diver_log2.csv")
transect_log2 <- read_csv("data/transect_log2.csv")
view(diver_log2)
view(transect_log2)
# Pay attention to the `by` argument - it's two columns now
left_join(transect_log2, diver_log2, by = c("site", "transect_num"))
left_join(transect_log2, diver_log2, by = c("site", "transect_num")) |>
  group_by(diver) |>
  summarize(total_fish = sum(n_seen))

# Homework tonight: combine dates, components, and joins













